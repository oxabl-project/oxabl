//! The hover text of a table and a field shows the validation expression and the
//! message of the `.df`, and nothing when the `.df` sets neither.

use oxabl_common::FileId;
use oxabl_pipeline::schema_hover::{field_markdown, table_markdown};
use oxabl_schema::{Schema, SchemaLoader};

const DF: &str = r#"ADD TABLE "cust"
  AREA "Data"
  VALEXP "cust-num > 0"
  VALMSG "A customer number is positive"

ADD FIELD "cust-num" OF "cust" AS integer
  VALEXP "cust-num < 100 AND `tick`"
  VALMSG "Under one hundred"
  ORDER 10

ADD FIELD "name" OF "cust" AS character
  VALEXP "name <> ''"
  ORDER 20

ADD TABLE "plain"
  AREA "Data"

ADD FIELD "id" OF "plain" AS integer
  ORDER 10

.
"#;

fn schema() -> Schema {
    SchemaLoader::load_file_after(DF, FileId::new(1), Schema::empty()).folded
}

#[test]
fn a_field_shows_its_validation_expression_and_message() {
    let schema = schema();
    let table = schema.table("cust").unwrap();
    let text = field_markdown(table, table.field("cust-num").unwrap());
    assert!(
        text.contains("Validation: `` cust-num < 100 AND `tick` ``"),
        "{text}"
    );
    assert!(text.contains("Message: `Under one hundred`"), "{text}");
}

#[test]
fn a_field_with_an_expression_and_no_message_shows_only_the_expression() {
    let schema = schema();
    let table = schema.table("cust").unwrap();
    let text = field_markdown(table, table.field("name").unwrap());
    assert!(text.contains("Validation: `name <> ''`"), "{text}");
    assert!(!text.contains("Message:"), "{text}");
}

#[test]
fn a_table_shows_its_validation_expression_and_message() {
    let schema = schema();
    let text = table_markdown(schema.table("cust").unwrap());
    assert!(text.contains("Validation: `cust-num > 0`"), "{text}");
    assert!(
        text.contains("Message: `A customer number is positive`"),
        "{text}"
    );
}

#[test]
fn an_object_with_no_validation_has_no_validation_line() {
    let schema = schema();
    let plain = schema.table("plain").unwrap();
    for text in [
        table_markdown(plain),
        field_markdown(plain, plain.field("id").unwrap()),
    ] {
        assert!(
            !text.contains("Validation:") && !text.contains("Message:"),
            "{text}"
        );
    }
}
