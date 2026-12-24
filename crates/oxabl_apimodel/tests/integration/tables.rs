//! Temp-tables and datasets, and what `LIKE` takes from its source.

use oxabl_apimodel::{ApiModel, Field, Member, Reason, TempTable};
use oxabl_common::FileId;
use oxabl_schema::{DatabaseFile, DatabaseFiles, SchemaLoader};
use oxabl_workspace::InMemoryFileSystem;

use crate::{model, model_with_schema, program, read_with, root_path, type_named};

fn data<'a>(model: &'a ApiModel, unit: &str, name: &str) -> &'a Member {
    let program = program(model, unit);
    program
        .data
        .iter()
        .find(|m| m.name == name)
        .unwrap_or_else(|| panic!("no {name} in {:?}", program.data))
}

fn table<'a>(model: &'a ApiModel, name: &str) -> &'a TempTable {
    let item = data(model, "a.p", name);
    item.table
        .as_deref()
        .unwrap_or_else(|| panic!("no table in {item:?}"))
}

fn field<'a>(table: &'a TempTable, name: &str) -> &'a Field {
    table
        .fields
        .iter()
        .find(|f| f.name == name)
        .unwrap_or_else(|| panic!("no field {name} in {:?}", table.fields))
}

/// The names of the fields of `table`, and those of its indexes with `*` on
/// the primary one.
fn shape(table: &TempTable) -> (Vec<&str>, Vec<String>) {
    let fields = table.fields.iter().map(|f| f.name.as_str()).collect();
    let indexes = table
        .indexes
        .iter()
        .map(|i| format!("{}{}", i.name, if i.primary { "*" } else { "" }))
        .collect();
    (fields, indexes)
}

fn type_of(field: &Field) -> Option<&str> {
    field.ty.as_ref()?.data_type.as_deref()
}

fn size(field: &Field) -> Option<u32> {
    field.extent.as_ref()?.size
}

const DF: &str = r#"ADD TABLE "Customer"

ADD FIELD "Name" OF "Customer" AS character
  FORMAT "x(30)"
  LABEL "Customer Name"
  INITIAL "new"
  ORDER 20

ADD FIELD "CustNum" OF "Customer" AS integer
  SERIALIZE-NAME "number"
  ORDER 10

ADD FIELD "Code" OF "Customer" AS character
  XML-NODE-TYPE "ATTRIBUTE"
  XML-NODE-NAME "code-id"
  ORDER 40

ADD FIELD "Phone" OF "Customer" AS character
  EXTENT 3
  ORDER 30

ADD INDEX "NumIdx" ON "Customer"
  UNIQUE
  PRIMARY
  INDEX-FIELD "CustNum" ASCENDING

ADD INDEX "NameIdx" ON "Customer"
  INDEX-FIELD "Name" DESCENDING
"#;

#[test]
fn a_field_has_its_declared_attributes() {
    let model = model(&[(
        "a.p",
        "DEFINE TEMP-TABLE ttOrder NO-UNDO SERIALIZE-NAME \"orders\"\n\
         \x20   NAMESPACE-URI \"urn:x\"\n\
         \x20   FIELD qty AS INTEGER SERIALIZE-NAME \"quantity\" INITIAL -1 FORMAT \">>9\"\n\
         \x20   FIELD note AS CHARACTER EXTENT 2 LABEL \"Note\" INIT [\"a\", \"b\"]\n\
         \x20   FIELD due AS DATE SERIALIZE-HIDDEN INITIAL TODAY\n\
         \x20   FIELD ref AS CHARACTER XML-NODE-TYPE \"ATTRIBUTE\" XML-NODE-NAME \"r\" INITIAL ?\n\
         \x20   INDEX pk IS PRIMARY UNIQUE qty DESCENDING note.\n",
    )]);
    let table = table(&model, "ttOrder");
    let serialization = table
        .serialization
        .clone()
        .unwrap_or_else(|| panic!("{table:?}"));
    assert_eq!(serialization.serialize_name.as_deref(), Some("orders"));
    assert_eq!(serialization.namespace_uri.as_deref(), Some("urn:x"));
    let qty = field(table, "qty");
    assert!(!qty.serialize_hidden && qty.label.is_none());
    assert_eq!(type_of(qty), Some("INTEGER"));
    assert_eq!(qty.serialize_name.as_deref(), Some("quantity"));
    assert_eq!(
        (qty.initial.clone(), qty.format.as_deref()),
        (vec!["-1".to_string()], Some(">>9"))
    );
    let note = field(table, "note");
    assert_eq!((size(note), note.label.as_deref()), (Some(2), Some("Note")));
    assert_eq!(note.initial, ["a", "b"]);
    let due = field(table, "due");
    assert!(due.serialize_hidden);
    assert_eq!(due.initial, ["TODAY"]);
    let reference = field(table, "ref");
    assert_eq!(reference.xml_node_type.as_deref(), Some("ATTRIBUTE"));
    assert_eq!(reference.xml_node_name.as_deref(), Some("r"));
    assert_eq!(reference.initial, ["?"]);
    let index = &table.indexes[0];
    assert!(index.primary && index.unique);
    let fields: Vec<_> = index
        .fields
        .iter()
        .map(|f| (f.name.as_str(), f.descending))
        .collect();
    assert_eq!(fields, [("qty", true), ("note", true)]);
}

#[test]
fn like_a_database_table_takes_its_fields_and_indexes() {
    let model = model_with_schema(
        &[(
            "a.p",
            "DEFINE TEMP-TABLE ttCust LIKE customer\n\x20   FIELD extra AS LOGICAL.\n",
        )],
        DF,
    );
    let table = table(&model, "ttCust");
    assert_eq!(table.like.as_deref(), Some("customer"));
    let (fields, indexes) = shape(table);
    assert_eq!(fields, ["CustNum", "Name", "Phone", "Code", "extra"]);
    let code = field(table, "Code");
    assert_eq!(code.xml_node_type.as_deref(), Some("ATTRIBUTE"));
    assert_eq!(code.xml_node_name.as_deref(), Some("code-id"));
    assert_eq!(indexes, ["NumIdx*", "NameIdx"]);
    let name = field(table, "Name");
    assert_eq!(name.from.as_deref(), Some("Customer"));
    assert_eq!(name.format.as_deref(), Some("x(30)"));
    assert_eq!(name.label.as_deref(), Some("Customer Name"));
    assert_eq!(name.initial, ["new"]);
    assert!(name.place.is_none());
    assert_eq!(
        field(table, "CustNum").serialize_name.as_deref(),
        Some("number")
    );
    assert_eq!(size(field(table, "Phone")), Some(3));
    assert_eq!(field(table, "extra").from, None);
    assert!(table.indexes[1].fields[0].descending);
    assert_eq!(table.indexes[0].from.as_deref(), Some("Customer"));
    assert!(data(&model, "a.p", "ttCust").complete);
}

#[test]
fn like_follows_temp_tables_buffers_and_index_choice() {
    let model = model_with_schema(
        &[(
            "a.p",
            "DEFINE BUFFER bCust FOR Customer.\n\
             DEFINE TEMP-TABLE ttOne REFERENCE-ONLY LIKE bCust USE-INDEX NameIdx\n\
             \x20   INDEX own IS UNIQUE CustNum.\n\
             DEFINE TEMP-TABLE ttTwo LIKE ttOne\n\x20   FIELD more AS DATE.\n\
             DEFINE TEMP-TABLE ttOwn LIKE Customer INDEX only CustNum.\n",
        )],
        DF,
    );
    let (_, indexes) = shape(table(&model, "ttOne"));
    assert_eq!(indexes, ["NameIdx*", "own"]);
    assert_eq!(table(&model, "ttOne").indexes[1].from, None);
    let two = table(&model, "ttTwo");
    assert_eq!(field(two, "Name").from.as_deref(), Some("ttOne"));
    assert_eq!(field(two, "more").from, None);
    assert_eq!(shape(two).1, ["NameIdx*", "own"]);
    assert_eq!(two.indexes[1].from.as_deref(), Some("ttOne"));
    assert_eq!(shape(table(&model, "ttOwn")).1, ["only*"]);
    assert!(program(&model, "a.p").data.iter().all(|m| m.complete));
}

#[test]
fn a_field_like_copies_its_source() {
    let model = model_with_schema(
        &[(
            "a.p",
            "DEFINE VARIABLE total AS DECIMAL EXTENT 4.\n\
             DEFINE VARIABLE copy LIKE total.\n\
             DEFINE INPUT PARAMETER pDay AS DATE.\n\
             DEFINE INPUT PARAMETER pDays AS DATE EXTENT 3.\n\
             DEFINE TEMP-TABLE ttA\n\
             \x20   FIELD a LIKE Customer.Name LABEL \"Other\"\n\
             \x20   FIELD b LIKE copy\n\
             \x20   FIELD c LIKE pDay\n\
             \x20   FIELD e LIKE pDays.\n\
             DEFINE TEMP-TABLE ttB\n\x20   FIELD d LIKE ttA.a.\n",
        )],
        DF,
    );
    let a = table(&model, "ttA");
    assert_eq!(type_of(field(a, "a")), Some("CHARACTER"));
    assert_eq!(field(a, "a").like.as_deref(), Some("Customer.Name"));
    assert_eq!(field(a, "a").label.as_deref(), Some("Other"));
    assert_eq!(field(a, "a").format.as_deref(), Some("x(30)"));
    assert_eq!(type_of(field(a, "b")), Some("DECIMAL"));
    assert_eq!(size(field(a, "b")), Some(4));
    assert_eq!(type_of(field(a, "c")), Some("DATE"));
    assert_eq!(size(field(a, "e")), Some(3));
    assert_eq!(type_of(field(table(&model, "ttB"), "d")), Some("CHARACTER"));
    assert!(program(&model, "a.p").data.iter().all(|m| m.complete));
}

#[test]
fn a_like_without_its_source_is_reported() {
    let model = model(&[(
        "a.p",
        "DEFINE TEMP-TABLE ttA LIKE Missing INDEX own f.\n\
         DEFINE TEMP-TABLE ttB LIKE ttA.\n\
         DEFINE TEMP-TABLE ttC\n\x20   FIELD g LIKE nothing.\n\
         DEFINE TEMP-TABLE ttD\n\x20   FIELD g AS DATE.\n",
    )]);
    for name in ["ttA", "ttB", "ttC"] {
        let item = data(&model, "a.p", name);
        assert_eq!(item.incomplete, [Reason::UnresolvedLike], "{name}");
        assert!(!item.complete);
    }
    assert!(data(&model, "a.p", "ttD").complete);
    // Which index of an unknown source is primary is unknown too.
    assert_eq!(shape(table(&model, "ttA")).1, ["own"]);
    let c = field(table(&model, "ttC"), "g");
    assert_eq!((c.like.as_deref(), type_of(c)), (Some("nothing"), None));
}

#[test]
fn a_source_that_is_not_whole_makes_the_copy_incomplete() {
    let model = model(&[(
        "a.p",
        "DEFINE TEMP-TABLE ttA\n\x20   FIELD f AS DATE\n\x20   {gone.i}.\n\
         DEFINE TEMP-TABLE ttB LIKE ttA.\n",
    )]);
    assert_eq!(
        data(&model, "a.p", "ttA").incomplete,
        [Reason::IncludeNotRead]
    );
    assert_eq!(
        data(&model, "a.p", "ttB").incomplete,
        [Reason::UnresolvedLike]
    );
}

#[test]
fn an_abbreviation_is_not_resolved_in_a_class_with_a_parent() {
    let body = "  DEFINE TEMP-TABLE ttA LIKE Cust.\nEND CLASS.\n";
    let model = model_with_schema(
        &[
            ("src/A.cls", &format!("CLASS A:\n{body}")),
            ("src/B.cls", &format!("CLASS B INHERITS A:\n{body}")),
        ],
        DF,
    );
    assert!(type_named(&model, "A").members[0].complete);
    assert_eq!(
        type_named(&model, "B").members[0].incomplete,
        [Reason::UnresolvedLike]
    );
}

#[test]
fn two_databases_give_a_table_only_when_the_name_is_certain() {
    let mut fs = InMemoryFileSystem::new();
    let add = |name: &str| format!("ADD TABLE \"{name}\"\nADD FIELD \"f\" OF \"{name}\" AS date\n");
    fs.insert(root_path("one.df"), add("Customer") + &add("Orders"));
    let other = "ADD TABLE \"Customer\"\nADD FIELD \"g\" OF \"Customer\" AS date\n";
    fs.insert(root_path("two.df"), other.to_string());
    let databases = [("one", 1), ("two", 2)].map(|(name, id)| DatabaseFiles {
        name: name.to_string(),
        files: vec![DatabaseFile {
            id: FileId::new(id),
            path: root_path(&format!("{name}.df")),
        }],
    });
    let (schema, problems) = SchemaLoader::load_databases(&databases, &[], &fs);
    assert!(problems.is_empty(), "{problems:?}");
    fs.insert(
        root_path("a.p"),
        "DEFINE TEMP-TABLE ttBoth LIKE Customer.\n\
         DEFINE TEMP-TABLE ttNamed LIKE two.Customer.\n\
         DEFINE TEMP-TABLE ttOne LIKE Orders.\n\
         DEFINE TEMP-TABLE ttShort LIKE Order.\n",
    );
    let model = read_with(&fs, &[root_path("a.p")], &schema, 1);
    let complete: Vec<_> = program(&model, "a.p")
        .data
        .iter()
        .map(|m| m.complete)
        .collect();
    assert_eq!(complete, [false, true, true, false]);
    // `two.Customer` is the table of that database, not of the other.
    let named = program(&model, "a.p").data[1].table.as_deref();
    assert_eq!(named.map(|t| shape(t).0), Some(vec!["g"]));
}

#[test]
fn a_dataset_has_its_buffers_and_relations() {
    let model = model(&[(
        "src/A.cls",
        "CLASS A:\n\
         \x20 DEFINE TEMP-TABLE ttOrder FIELD num AS INTEGER.\n\
         \x20 DEFINE TEMP-TABLE ttLine FIELD num AS INTEGER.\n\
         \x20 DEFINE PUBLIC SERIALIZABLE DATASET dsOrder SERIALIZE-NAME \"order\"\n\
         \x20     NAMESPACE-URI \"urn:o\" FOR ttOrder, ttLine\n\
         \x20     DATA-RELATION rel FOR ttOrder, ttLine\n\
         \x20         RELATION-FIELDS (num, num) NESTED FOREIGN-KEY-HIDDEN.\n\
         END CLASS.\n",
    )]);
    let item = &type_named(&model, "A").members[2];
    assert!(item.complete, "{:?}", item.incomplete);
    let Some(dataset) = item.dataset.as_deref() else {
        panic!("no dataset in {item:?}");
    };
    assert_eq!(dataset.buffers, ["ttOrder", "ttLine"]);
    let serialization = dataset
        .serialization
        .clone()
        .unwrap_or_else(|| panic!("{dataset:?}"));
    assert_eq!(serialization.serialize_name.as_deref(), Some("order"));
    assert_eq!(serialization.namespace_uri.as_deref(), Some("urn:o"));
    let relation = &dataset.relations[0];
    assert_eq!(relation.name.as_deref(), Some("rel"));
    assert_eq!(
        (relation.parent.as_str(), relation.child.as_str()),
        ("ttOrder", "ttLine")
    );
    assert_eq!(relation.fields[0].child, "num");
    assert!(relation.nested && relation.foreign_key_hidden);
}

#[test]
fn a_dataset_clause_that_is_not_read_is_reported() {
    let model = model(&[(
        "a.p",
        "DEFINE TEMP-TABLE ttA FIELD num AS INTEGER.\n\
         DEFINE DATASET ds FOR ttA SOMETHING-ELSE.\n",
    )]);
    assert_eq!(data(&model, "a.p", "ds").incomplete, [Reason::UnreadClause]);
}

#[test]
fn a_like_that_the_parser_skips_is_reported() {
    let model = model_with_schema(
        &[(
            "a.p",
            "DEFINE TEMP-TABLE ttA SOMETHING-ELSE LIKE Customer.\n\
             DEFINE TEMP-TABLE ttB SOMETHING-ELSE FIELD f AS DATE.\n",
        )],
        DF,
    );
    assert_eq!(
        data(&model, "a.p", "ttA").incomplete,
        [Reason::UnreadClause]
    );
    assert!(data(&model, "a.p", "ttB").complete);
}

#[test]
fn the_tables_of_a_program_carry_their_annotations_and_sharing() {
    let model = model(&[(
        "a.p",
        "@openapi.openedge.entity.primarykey (fields=\"num\").\n\
         DEFINE NEW SHARED TEMP-TABLE ttA FIELD num AS INTEGER.\n\
         DEFINE TEMP-TABLE ttB FIELD num AS INTEGER.\n",
    )]);
    let program = program(&model, "a.p");
    let names: Vec<_> = program.data.iter().map(|m| m.name.as_str()).collect();
    assert_eq!(names, ["ttA", "ttB"]);
    assert_eq!(program.data[0].annotations.len(), 1);
    assert_eq!(program.shared[0].name, "ttA");
}

#[test]
fn each_written_initial_value_is_one_value() {
    let model = model(&[(
        "a.p",
        "DEFINE TEMP-TABLE ttA\n\
         \x20   FIELD a AS INTEGER EXTENT 2 INITIAL [1, 2] LABEL \"n\"\n\
         \x20   FIELD b AS DATE EXTENT 2 INITIAL [DATE(INTEGER(\"1\"), 2, 2026), TODAY]\n\
         \x20   FIELD c AS DATE INITIAL 12/31/2026\n\
         \x20   FIELD d AS DATE EXTENT 2 INIT [1/2/2026, ?] FORMAT \"99/99/9999\".\n",
    )]);
    let table = table(&model, "ttA");
    assert_eq!(field(table, "a").initial, ["1", "2"]);
    assert_eq!(
        field(table, "b").initial,
        ["DATE(INTEGER(\"1\"), 2, 2026)", "TODAY"]
    );
    assert_eq!(field(table, "c").initial, ["12/31/2026"]);
    assert_eq!(field(table, "d").initial, ["1/2/2026", "?"]);
}

#[test]
fn a_field_with_extent_zero_has_no_size() {
    let model = model_with_schema(
        &[(
            "a.p",
            "DEFINE TEMP-TABLE ttA FIELD a AS INTEGER EXTENT 0.\n\
             DEFINE TEMP-TABLE ttB LIKE Dyn.\n",
        )],
        "ADD TABLE \"Dyn\"\nADD FIELD \"d\" OF \"Dyn\" AS integer\n  EXTENT 0\n",
    );
    assert_eq!(size(field(table(&model, "ttA"), "a")), None);
    assert_eq!(size(field(table(&model, "ttB"), "d")), None);
}

#[test]
fn text_that_is_not_read_after_a_statement_is_not_part_of_it() {
    let model = model(&[(
        "a.p",
        "DEFINE TEMP-TABLE ttA FIELD num AS INTEGER.\n\
         DEFINE DATASET ds FOR ttA.) .\n",
    )]);
    let item = data(&model, "a.p", "ds");
    assert!(item.complete, "{:?}", item.incomplete);
}
