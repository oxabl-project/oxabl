//! What the loaded schema says about one table or one field, as short
//! Markdown for a hover.
//!
//! Each function reads one table of an `oxabl_schema::Schema` and nothing
//! else, so another request that shows a table (a schema browser) can use the
//! same text.

use oxabl_schema::{EffectiveIndex, Field, Index, Schema, SchemaType, Table, TableId, Trigger};

/// The most indexes a hover lists; the rest are counted.
const MAX_INDEXES: usize = 8;

/// A table: its name, label and description, how many fields it has, and its
/// indexes with their fields.
pub fn table_markdown(table: &Table) -> String {
    table_titled(table, &table.display_name, None)
}

/// [`table_markdown`] of table `id` of `schema`. With two or more databases
/// the title is `db.table` and the facts name the database.
pub fn table_in(schema: &Schema, id: TableId) -> Option<String> {
    let table = schema.get_by_id(id)?;
    let database = schema.is_multi().then(|| {
        schema.databases()[schema.database_of(id).index()]
            .display_name
            .as_str()
    });
    Some(table_titled(table, schema.qualified_name(id), database))
}

/// [`field_markdown`] of `field`, a field of table `id` of `schema`. With two
/// or more databases the title is `db.table.field`.
pub fn field_in(schema: &Schema, id: TableId, field: &Field) -> Option<String> {
    let table = schema.get_by_id(id)?;
    Some(field_titled(table, schema.qualified_name(id), field))
}

fn table_titled(table: &Table, name: &str, database: Option<&str>) -> String {
    let mut out = code(&format!("TABLE {name}"));
    let mut facts = Vec::new();
    if let Some(database) = database {
        facts.push(format!("Database table, {database}"));
    }
    if let Some(label) = non_empty(&table.label) {
        facts.push(format!("Label: {}", inline(label)));
    }
    if let Some(category) = non_empty(&table.category) {
        facts.push(format!("Category: {}", inline(category)));
    }
    facts.push(format!("Fields: {}", table.fields.len()));
    if table.multitenant {
        facts.push("Multi-tenant".to_string());
    }
    if let Some(pool) = non_empty(&table.buffer_pool) {
        facts.push(format!("Buffer pool: {}", inline(pool)));
    }
    if table.encryption == Some(true) {
        facts.push(match non_empty(&table.cipher_name) {
            Some(cipher) => format!("Encryption: {}", inline(cipher)),
            None => "Encrypted".to_string(),
        });
    }
    out.push_str("\n\n");
    out.push_str(&facts.join(" · "));
    if let Some(description) = non_empty(&table.description) {
        out.push_str("\n\n");
        out.push_str(&plain(description));
    }
    validation_lines(&mut out, table.valexp.as_deref(), table.valmsg.as_deref());
    trigger_lines(&mut out, &table.triggers);
    let indexes: Vec<EffectiveIndex> = table
        .indexes
        .iter()
        .map(EffectiveIndex::from_schema)
        .collect();
    if !indexes.is_empty() {
        out.push_str("\n\nIndexes:");
        let local: Vec<bool> = table.indexes.iter().map(|i| i.is_local).collect();
        index_lines_marked(&mut out, &indexes, &local);
    }
    out
}

/// A field of `table`: its type, format, label, initial value and
/// description, and the indexes of `table` it takes part in.
pub fn field_markdown(table: &Table, field: &Field) -> String {
    field_titled(table, &table.display_name, field)
}

fn field_titled(table: &Table, table_name: &str, field: &Field) -> String {
    let mut line = format!("FIELD {table_name}.{}", field.display_name);
    let typed = type_name(&field.data_type);
    if let Some(type_name) = &typed {
        line.push_str(&format!(" AS {type_name}"));
    }
    match field.extent {
        Some(0) => line.push_str(" EXTENT"),
        Some(n) => line.push_str(&format!(" EXTENT {n}")),
        None => {}
    }
    let mut out = code(&line);
    let mut facts = Vec::new();
    if typed.is_none() {
        facts.push("Type: unknown".to_string());
    }
    if let Some(format) = non_empty(&field.format) {
        facts.push(format!("Format: {}", inline(format)));
    }
    if let Some(label) = non_empty(&field.label) {
        facts.push(format!("Label: {}", inline(label)));
    }
    if let Some(label) = non_empty(&field.column_label) {
        facts.push(format!("Column label: {}", inline(label)));
    }
    if field.initial_is_unknown() {
        facts.push(format!("Initial: {}", inline("?")));
    } else if let Some(initial) = non_empty(&field.initial) {
        facts.push(format!("Initial: {}", inline(initial)));
    }
    if field.mandatory {
        facts.push("Mandatory".to_string());
    }
    if let Some(details) = field.details.as_deref() {
        if let Some(area) = non_empty(&details.lob_area) {
            facts.push(format!("LOB area: {}", inline(area)));
        }
        if let Some(size) = non_empty(&details.lob_size) {
            facts.push(format!("LOB size: {}", inline(size)));
        }
    }
    if !facts.is_empty() {
        out.push_str("\n\n");
        out.push_str(&facts.join(" · "));
    }
    if let Some(description) = non_empty(&field.description) {
        out.push_str("\n\n");
        out.push_str(&plain(description));
    }
    validation_lines(&mut out, field.valexp.as_deref(), field.valmsg.as_deref());
    trigger_lines(&mut out, field.triggers());
    let used: Vec<&Index> = table
        .indexes
        .iter()
        .filter(|index| index.fields.iter().any(|part| part.name == field.name))
        .collect();
    let indexes: Vec<EffectiveIndex> = used
        .iter()
        .map(|i| EffectiveIndex::from_schema(i))
        .collect();
    out.push_str("\n\n");
    if indexes.is_empty() {
        out.push_str("In no index.");
    } else {
        out.push_str("Indexes:");
        let local: Vec<bool> = used.iter().map(|i| i.is_local).collect();
        index_lines_marked(&mut out, &indexes, &local);
    }
    out
}

/// What the hover text of [`table_markdown`] or [`field_markdown`] is about:
/// the table, and the field for a field. `None` for any other text. The title
/// line of those two texts is the only thing read, so a client that adds a line
/// about a table or a field (its use in the workspace) need not carry the
/// table through the answers of a hover.
pub fn subject(markdown: &str) -> Option<(String, Option<String>)> {
    let mut lines = markdown.lines();
    let fence = lines.next()?;
    let title = lines.next()?;
    if !fence.starts_with("```") || !fence.ends_with("abl") {
        return None;
    }
    if let Some(table) = title.strip_prefix("TABLE ") {
        return Some((table.trim().to_string(), None));
    }
    let named = title.strip_prefix("FIELD ")?.split(' ').next()?;
    let (table, field) = named.split_once('.')?;
    Some((table.to_string(), Some(field.to_string())))
}

/// One list line per index: its name, its flags and its fields.
pub(crate) fn index_lines(out: &mut String, indexes: &[EffectiveIndex]) {
    index_lines_marked(out, indexes, &[]);
}

/// [`index_lines`], with the `local` flag for the indexes that `local` marks
/// (an index past the end of `local` is not local).
fn index_lines_marked(out: &mut String, indexes: &[EffectiveIndex], local: &[bool]) {
    for (at, index) in indexes.iter().enumerate().take(MAX_INDEXES) {
        let mut flags = Vec::new();
        for (set, flag) in [
            (index.primary, "primary"),
            (index.unique, "unique"),
            (index.word, "word"),
            (index.inactive, "inactive"),
            (local.get(at).copied().unwrap_or(false), "local"),
        ] {
            if set {
                flags.push(flag);
            }
        }
        out.push_str(&format!("\n- {}", inline(&index.name)));
        if !flags.is_empty() {
            out.push_str(&format!(" ({})", flags.join(", ")));
        }
        if !index.fields.is_empty() {
            out.push_str(&format!(": {}", index.fields.join(", ")));
        }
    }
    if indexes.len() > MAX_INDEXES {
        out.push_str(&format!("\n- and {} more", indexes.len() - MAX_INDEXES));
    }
}

/// The validation expression of a table or a field, and the message that a
/// failed validation shows.
fn validation_lines(out: &mut String, expression: Option<&str>, message: Option<&str>) {
    fn present(text: Option<&str>) -> Option<&str> {
        text.map(str::trim).filter(|text| !text.is_empty())
    }
    if let Some(expression) = present(expression) {
        out.push_str(&format!("\n\nValidation: {}", inline(expression)));
    }
    if let Some(message) = present(message) {
        out.push_str(&format!("\n\nMessage: {}", inline(message)));
    }
}

/// One list line per trigger: its event and its procedure.
fn trigger_lines(out: &mut String, triggers: &[Trigger]) {
    if triggers.is_empty() {
        return;
    }
    out.push_str("\n\nTriggers:");
    for trigger in triggers.iter().take(MAX_INDEXES) {
        out.push_str(&format!("\n- {}", inline(&trigger.event)));
        if let Some(procedure) = non_empty(&trigger.procedure) {
            out.push_str(&format!(" → {}", inline(procedure)));
        }
    }
    if triggers.len() > MAX_INDEXES {
        out.push_str(&format!("\n- and {} more", triggers.len() - MAX_INDEXES));
    }
}

/// The ABL keyword of a schema type; `None` for a type the `.df` did not
/// give in a form oxabl reads.
pub(crate) fn type_name(data_type: &SchemaType) -> Option<String> {
    let name = match data_type {
        SchemaType::Integer => "INTEGER",
        SchemaType::Int64 => "INT64",
        SchemaType::Decimal => "DECIMAL",
        SchemaType::Character => "CHARACTER",
        SchemaType::Longchar => "LONGCHAR",
        SchemaType::Logical => "LOGICAL",
        SchemaType::Date => "DATE",
        SchemaType::Datetime => "DATETIME",
        SchemaType::DatetimeTz => "DATETIME-TZ",
        SchemaType::Handle => "HANDLE",
        SchemaType::Raw => "RAW",
        SchemaType::Recid => "RECID",
        SchemaType::Rowid => "ROWID",
        SchemaType::Blob => "BLOB",
        SchemaType::Clob => "CLOB",
        SchemaType::Unknown(written) => return Some(written.as_str().to_ascii_uppercase()),
        SchemaType::Error => return None,
    };
    Some(name.to_string())
}

fn non_empty(value: &Option<String>) -> Option<&str> {
    value.as_deref().map(str::trim).filter(|v| !v.is_empty())
}

/// An ABL code block. Its fence is longer than any run of backticks in
/// `text`, so no text closes it.
pub(crate) fn code(text: &str) -> String {
    let fence = "`".repeat((longest_backtick_run(text) + 1).max(3));
    format!("{fence}abl\n{text}\n{fence}")
}

/// `text` as a Markdown code span, on one line. The fence is longer than any
/// run of backticks in the text, and a space pads a text that starts or ends
/// with a backtick.
pub(crate) fn inline(text: &str) -> String {
    let text = one_line(text);
    let fence = "`".repeat(longest_backtick_run(&text) + 1);
    let pad = if text.starts_with('`') || text.ends_with('`') {
        " "
    } else {
        ""
    };
    format!("{fence}{pad}{text}{pad}{fence}")
}

fn longest_backtick_run(text: &str) -> usize {
    text.split(|c| c != '`').map(str::len).max().unwrap_or(0)
}

/// `text` as plain Markdown on one line, with the characters that Markdown
/// reads as markup escaped.
pub(crate) fn plain(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    for c in one_line(text).chars() {
        if matches!(
            c,
            '\\' | '`' | '*' | '_' | '[' | ']' | '<' | '>' | '#' | '|' | '!'
        ) {
            out.push('\\');
        }
        out.push(c);
    }
    out
}

/// The longest text kept on one line, in characters.
const MAX_LINE: usize = 160;

fn one_line(text: &str) -> String {
    let mut line = text.split_whitespace().collect::<Vec<_>>().join(" ");
    if line.chars().count() > MAX_LINE {
        line = line.chars().take(MAX_LINE).collect::<String>() + "…";
    }
    line
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_schema::test_support::schema_from_df;

    #[test]
    fn the_subject_of_a_table_and_of_a_field_is_read_back() {
        let schema = schema_from_df(
            "ADD TABLE \"order-line\"\n  AREA \"Data\"\n\n\
             ADD FIELD \"Item-Num\" OF \"order-line\" AS integer\n  EXTENT 3\n  ORDER 10\n\n.\n",
        );
        let table = schema.table("order-line").unwrap();
        assert_eq!(
            subject(&table_markdown(table)),
            Some(("order-line".to_string(), None))
        );
        let field = table.field("item-num").unwrap();
        assert_eq!(
            subject(&field_markdown(table, field)),
            Some(("order-line".to_string(), Some("Item-Num".to_string())))
        );
    }

    #[test]
    fn another_text_has_no_subject() {
        assert_eq!(subject(&code("TEMP-TABLE tt")), None);
        assert_eq!(subject("TABLE x"), None);
        assert_eq!(subject(""), None);
        assert_eq!(subject(&code("FIELD nodot")), None);
    }
}
