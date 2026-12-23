//! Test-only schema fixtures, gated behind the `test-support` feature.
//!
//! Downstream crates (`oxabl_semantic`, `oxabl_lint`, `oxabl_analyze`) enable
//! the feature from their dev-dependencies to share one canonical loader-built
//! schema instead of copy-pasting `.df` fixtures per test module. Schemas are
//! built through [`SchemaLoader`] so table ids and the [`SchemaRevision`]
//! (crate::SchemaRevision) are loader-minted, never hand-constructed.

use std::path::PathBuf;

use oxabl_workspace::InMemoryFileSystem;

use crate::print::{fields_in_dump_order, indexes_in_dump_order, tables_in_dump_order};
use crate::{Schema, SchemaLoader};

/// `.df` source for the canonical test fixture:
/// `Customer(CustNum INTEGER, Name CHARACTER)`.
pub const CUSTOMER_DF: &str = r#"
ADD TABLE "Customer"
ADD FIELD "CustNum" OF "Customer" AS integer
ADD FIELD "Name" OF "Customer" AS character
"#;

/// Build a [`Schema`] from inline `.df` text via the real loader.
///
/// Panics if the text produces any load diagnostics — a fixture that fails
/// to load cleanly is a bug in the test, not a case to tolerate.
pub fn schema_from_df(df: &str) -> Schema {
    let path = PathBuf::from("/test.df");
    let mut fs = InMemoryFileSystem::new();
    fs.insert(path.clone(), df.to_string());
    let (schema, diags) = SchemaLoader::load_files(&[path], &fs);
    assert!(diags.is_empty(), "test .df should load cleanly: {diags:?}");
    schema
}

/// The canonical test schema: one `Customer` table with an INTEGER and a
/// CHARACTER field (see [`CUSTOMER_DF`]).
pub fn customer_schema() -> Schema {
    schema_from_df(CUSTOMER_DF)
}

/// Every model value of `schema`, one line for each table, field, index and
/// sequence, with the source spans left out. The sequences are in the order of
/// the model; the tables, and the fields and indexes of a table, are in the
/// order of the dump (`print` writes them so), because the order of those
/// objects is the order of the file and not a value of the model. Two
/// schemas that give the same text hold the same model, so a test compares the
/// text of a schema with the text of its printed and loaded form.
///
/// The extras of a field are listed in order of their text: the printer
/// writes the ones that the dump places among the known attributes where it
/// places them, so the order of the extras is not part of the model.
///
/// The records are taken apart without a `..`, so a new field of a record
/// does not compile here until the text shows it.
pub fn model_text(schema: &Schema) -> String {
    let mut out = String::new();
    for sequence in schema.sequences() {
        let crate::Sequence {
            name: _,
            display_name,
            initial,
            increment,
            min_val,
            max_val,
            cycle_on_limit,
            source: _,
            database: _,
        } = sequence;
        push_line(
            &mut out,
            format!(
                "sequence {display_name:?} initial={initial:?} increment={increment:?} \
             min_val={min_val:?} max_val={max_val:?} cycle_on_limit={cycle_on_limit:?}"
            ),
        );
    }
    for table in tables_in_dump_order(schema) {
        table_text(&mut out, table);
        for field in fields_in_dump_order(table) {
            field_text(&mut out, &table.display_name, field);
        }
        for index in indexes_in_dump_order(table) {
            index_text(&mut out, &table.display_name, index);
        }
    }
    out
}

fn table_text(out: &mut String, table: &crate::Table) {
    let crate::Table {
        name: _,
        display_name,
        fields: _,
        indexes: _,
        area,
        description,
        dump_name,
        frozen,
        hidden,
        label,
        valexp,
        valmsg,
        triggers,
        category,
        multitenant,
        keep_default_area,
        buffer_pool,
        encryption,
        cipher_name,
        source: _,
        database: _,
    } = table;
    push_line(
        out,
        format!(
            "table {display_name:?} area={area:?} description={description:?} \
         dump_name={dump_name:?} frozen={frozen:?} hidden={hidden:?} label={label:?} \
         valexp={valexp:?} valmsg={valmsg:?} triggers={triggers:?} category={category:?} \
         multitenant={multitenant:?} keep_default_area={keep_default_area:?} \
         buffer_pool={buffer_pool:?} encryption={encryption:?} cipher_name={cipher_name:?}"
        ),
    );
}

fn field_text(out: &mut String, table: &str, field: &crate::Field) {
    let crate::Field {
        name: _,
        display_name,
        data_type,
        extent,
        mandatory,
        case_sensitive,
        format,
        label,
        initial,
        description,
        decimals,
        position,
        order,
        max_width,
        help,
        valexp,
        valmsg,
        column_label,
        details,
        extras,
        source: _,
    } = field;
    let mut extras: Vec<_> = extras
        .iter()
        .map(|(key, value)| format!("{key}={value:?}"))
        .collect();
    extras.sort();
    push_line(
        out,
        format!(
            "field {table:?}.{display_name:?} type={data_type:?} extent={extent:?} \
         mandatory={mandatory:?} case_sensitive={case_sensitive:?} format={format:?} \
         label={label:?} initial={initial:?} description={description:?} \
         decimals={decimals:?} position={position:?} order={order:?} max_width={max_width:?} \
         help={help:?} valexp={valexp:?} valmsg={valmsg:?} column_label={column_label:?} \
         details={details:?} extras={extras:?}"
        ),
    );
}

fn index_text(out: &mut String, table: &str, index: &crate::Index) {
    let crate::Index {
        name: _,
        display_name,
        unique,
        primary,
        word,
        inactive,
        is_local,
        area,
        description,
        fields,
        source: _,
    } = index;
    push_line(
        out,
        format!(
            "index {table:?}.{display_name:?} unique={unique:?} primary={primary:?} word={word:?} \
         inactive={inactive:?} is_local={is_local:?} area={area:?} description={description:?} \
         fields={fields:?}"
        ),
    );
}

fn push_line(out: &mut String, line: String) {
    out.push_str(&line);
    out.push('\n');
}
