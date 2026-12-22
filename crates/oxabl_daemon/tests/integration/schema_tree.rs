//! `oxabl/schemaTree` through the dispatch table: the same tree as
//! `oxabl_pipeline::schema_view`, byte spans for every node, and the attribute
//! places on request.

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_daemon::{ClientContext, Dispatch, SessionHost, default_dispatch};
use oxabl_daemon_protocol::{
    ByteSpan, ClientKind, HandshakeRequest, SchemaIdentity, SchemaTableAnswer, SchemaTreeAnswer,
    SchemaTreeDatabase, SchemaTreeField, SchemaTreeIndex, SchemaTreeRequest, SchemaTreeResponse,
    SchemaTreeSequence, SchemaTreeTable, method,
};
use oxabl_pipeline::{
    ConfigOverrides, PipelineConfig, SchemaDatabase, SchemaField, SchemaIndex, SchemaSequence,
    SchemaTable, schema_view_table, schema_view_until,
};
use serde_json::{Value, json};

const CONFIG: &str = "[workspace]\nname = \"shop\"\n\
                      [workspace.schema]\n\
                      files = [\"db/base.df\", \"db/delta.df\"]\n";

const BASE: &str = r#"ADD TABLE "Customer"
  AREA "Data"
  DUMP-NAME "cust"

ADD FIELD "CustNum" OF "Customer" AS integer
  FORMAT ">>>>9"
  INITIAL "0"
  ORDER 10

ADD FIELD "Name" OF "Customer" AS character
  FORMAT "x(20)"
  ORDER 20

ADD INDEX "CustNum" ON "Customer"
  UNIQUE
  PRIMARY
  INDEX-FIELD "CustNum" ASCENDING

ADD TABLE "Größe"
  AREA "Data"

ADD FIELD "Breite-ü" OF "Größe" AS decimal
  FORMAT "->>,>>9.99"
  ORDER 10

ADD SEQUENCE "NextCust"
  INITIAL 1
  INCREMENT 1
"#;

const DELTA: &str = r#"ADD FIELD "Phone" OF "Customer" AS character
  FORMAT "x(20)"
  ORDER 30

UPDATE FIELD "Name" OF "Customer"
  LABEL "Customer name"
"#;

struct Daemon {
    dispatch: Dispatch,
    host: SessionHost,
    client: ClientContext,
    root: PathBuf,
}

impl Daemon {
    fn start(root: &Path) -> Daemon {
        let dispatch = default_dispatch();
        let host = SessionHost::new();
        let mut client = ClientContext::default();
        dispatch
            .call(
                &host,
                &mut client,
                method::HANDSHAKE,
                serde_json::to_value(HandshakeRequest::new(
                    ClientKind::Editor,
                    root.to_string_lossy(),
                ))
                .unwrap(),
            )
            .expect("the handshake");
        Daemon {
            dispatch,
            host,
            client,
            root: oxabl_common::canonical_path(root).unwrap(),
        }
    }

    fn call(&mut self, params: Value) -> SchemaTreeResponse {
        let answer = self
            .dispatch
            .call(&self.host, &mut self.client, method::SCHEMA_TREE, params)
            .unwrap_or_else(|error| panic!("the schema tree failed: {error}"));
        serde_json::from_value(answer).unwrap()
    }

    fn tree(&mut self, params: Value) -> oxabl_daemon_protocol::SchemaTreeView {
        match self.call(params).answer {
            SchemaTreeAnswer::Tree(tree) => tree,
            SchemaTreeAnswer::Table(_) => panic!("a tree request gave a table answer"),
        }
    }
}

fn workspace() -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    fs::create_dir(dir.path().join("db")).unwrap();
    fs::write(dir.path().join("oxabl.toml"), CONFIG).unwrap();
    fs::write(dir.path().join("db/base.df"), BASE).unwrap();
    fs::write(dir.path().join("db/delta.df"), DELTA).unwrap();
    dir
}

fn byte_span(span: oxabl_ast::Span) -> ByteSpan {
    ByteSpan {
        start: span.start,
        end: span.end,
    }
}

/// Remove the keys that differ between the pipeline's tree (`range`) and the
/// wire's (`span`, `attributes`), so the rest must be the same.
fn strip(value: &mut Value) {
    match value {
        Value::Object(map) => {
            map.remove("range");
            map.remove("span");
            map.remove("attributes");
            for child in map.values_mut() {
                strip(child);
            }
        }
        Value::Array(items) => {
            for item in items {
                strip(item);
            }
        }
        _ => {}
    }
}

#[track_caller]
fn assert_table_spans(actual: &SchemaTreeTable, expected: &SchemaTable) {
    assert_eq!(actual.name, expected.name);
    assert_eq!(actual.span, byte_span(expected.span), "{}", actual.name);
    assert_eq!(actual.fields.len(), expected.fields.len());
    for (actual, expected) in actual.fields.iter().zip(&expected.fields) {
        assert_field_spans(actual, expected);
    }
    assert_eq!(actual.indexes.len(), expected.indexes.len());
    for (actual, expected) in actual.indexes.iter().zip(&expected.indexes) {
        assert_index_spans(actual, expected);
    }
}

#[track_caller]
fn assert_field_spans(actual: &SchemaTreeField, expected: &SchemaField) {
    assert_eq!(actual.name, expected.name);
    assert_eq!(actual.span, byte_span(expected.span), "{}", actual.name);
}

#[track_caller]
fn assert_index_spans(actual: &SchemaTreeIndex, expected: &SchemaIndex) {
    assert_eq!(actual.name, expected.name);
    assert_eq!(actual.span, byte_span(expected.span), "{}", actual.name);
}

#[track_caller]
fn assert_sequence_spans(actual: &SchemaTreeSequence, expected: &SchemaSequence) {
    assert_eq!(actual.name, expected.name);
    assert_eq!(actual.span, byte_span(expected.span), "{}", actual.name);
}

#[track_caller]
fn assert_database_spans(actual: &SchemaTreeDatabase, expected: &SchemaDatabase) {
    assert_eq!(actual.name, expected.name);
    assert_eq!(actual.path, expected.path);
    assert_eq!(actual.complete, expected.complete);
    assert_eq!(actual.problems.len(), expected.problems.len());
    for (actual, expected) in actual.problems.iter().zip(&expected.problems) {
        assert_eq!(actual.span, expected.span.map(byte_span), "{}", actual.code);
    }
    assert_eq!(actual.tables.len(), expected.tables.len());
    for (actual, expected) in actual.tables.iter().zip(&expected.tables) {
        assert_table_spans(actual, expected);
    }
    assert_eq!(actual.sequences.len(), expected.sequences.len());
    for (actual, expected) in actual.sequences.iter().zip(&expected.sequences) {
        assert_sequence_spans(actual, expected);
    }
}

#[test]
fn the_answer_is_the_pipeline_tree_with_byte_spans() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let expected =
        schema_view_until(dir.path(), &ConfigOverrides::default(), &|| false).expect("the tree");
    let actual = daemon.tree(json!({}));

    assert_eq!(actual.databases.len(), expected.databases.len());
    for (actual, expected) in actual.databases.iter().zip(&expected.databases) {
        assert_database_spans(actual, expected);
    }

    let mut actual_json = serde_json::to_value(&actual).unwrap();
    let mut expected_json = serde_json::to_value(&expected).unwrap();
    strip(&mut actual_json);
    strip(&mut expected_json);
    assert_eq!(actual_json, expected_json);
}

#[test]
fn a_table_request_gives_the_table_of_that_database() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let base = oxabl_common::canonical_path(dir.path().join("db/base.df")).unwrap();
    let (expected_database, expected_table) =
        schema_view_table(dir.path(), &ConfigOverrides::default(), &base, "customer")
            .expect("the request")
            .expect("the table");

    let answer = daemon.call(json!({
        "table": {"database": base, "table": "CUSTOMER"}
    }));
    let SchemaTreeAnswer::Table(Some(SchemaTableAnswer { database, table })) = answer.answer else {
        panic!("no table answer: {:?}", answer.answer);
    };
    assert_eq!(database.name, expected_database.name);
    assert_eq!(database.path, expected_database.path);
    assert_eq!(database.complete, expected_database.complete);
    assert_table_spans(&table, &expected_table);

    let mut actual_json = serde_json::to_value(&table).unwrap();
    let mut expected_json = serde_json::to_value(&expected_table).unwrap();
    strip(&mut actual_json);
    strip(&mut expected_json);
    assert_eq!(actual_json, expected_json);

    let missing = daemon.call(json!({
        "table": {"database": base, "table": "NoSuchTable"}
    }));
    assert!(matches!(missing.answer, SchemaTreeAnswer::Table(None)));
}

#[test]
fn attributes_give_the_format_keyword_and_value_of_a_field() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let tree = daemon.tree(json!({"attributes": true}));
    let base = tree
        .databases
        .iter()
        .find(|database| database.name == "base")
        .expect("the base database");
    let customer = base
        .tables
        .iter()
        .find(|table| table.name == "Customer")
        .expect("Customer");
    let name = customer
        .fields
        .iter()
        .find(|field| field.name == "Name")
        .expect("Name");
    let format = name
        .attributes
        .iter()
        .find(|attribute| attribute.name == "FORMAT")
        .expect("the FORMAT attribute");
    let text = fs::read_to_string(dir.path().join("db/base.df")).unwrap();
    let keyword = &text[format.keyword.start as usize..format.keyword.end as usize];
    assert_eq!(keyword, "FORMAT");
    let value = format.value.expect("the value span");
    assert_eq!(&text[value.start as usize..value.end as usize], "\"x(20)\"");
}

#[test]
fn the_schema_is_the_one_of_the_session() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let (config, _warnings) = PipelineConfig::resolve(dir.path(), &Default::default());
    assert!(config.schema_loaded);
    let expected = SchemaIdentity {
        revision: config.schema.revision().raw(),
        table_count: u32::try_from(config.schema.len()).unwrap_or(u32::MAX),
        loaded: true,
    };
    daemon
        .host
        .with(|sessions| sessions.for_root(&daemon.root).install_config(config));

    let answer = daemon.call(json!({}));
    assert_eq!(answer.schema, expected);
}

#[test]
fn a_null_request_is_the_whole_tree() {
    let dir = workspace();
    let mut daemon = Daemon::start(dir.path());
    let answer = daemon.call(Value::Null);
    assert!(matches!(answer.answer, SchemaTreeAnswer::Tree(_)));
}

#[test]
fn an_anchor_outside_the_root_is_invalid_params() {
    let dir = workspace();
    let outside = tempfile::tempdir().unwrap();
    let daemon = Daemon::start(dir.path());
    let error = oxabl_daemon::schema_tree::answer(
        &daemon.host,
        &daemon.root,
        outside.path(),
        &SchemaTreeRequest::default(),
        &|| false,
    )
    .expect_err("an anchor outside the root is refused");
    assert_eq!(error.code, -32602, "{error}");
}
