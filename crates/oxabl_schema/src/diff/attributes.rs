//! The attributes that a diff compares, one table for each kind of object.
//!
//! A row names the `.df` keyword, says whether the attribute is logical or
//! physical, and reads one value of the model as the text a `.df` would write
//! for it (`"x(8)"`, `yes`, `10`). Two objects differ in an attribute when the
//! two texts differ, so a value has one spelling and a `None` is an attribute
//! the `.df` does not set. A test of this module destructures every model
//! struct, so a new public field fails the build until it has a row.

use std::collections::BTreeMap;

use crate::atom::fold_atom;
use crate::schema::{Field, Index, IndexField, Table, Trigger};
use crate::schema::{SchemaType, Sequence};

/// Whether an attribute says what the data is, or where the database keeps it.
///
/// A dump of a database holds storage that a project's `.df` may not (areas,
/// buffer pools), so a comparison of the two ignores the physical class by
/// default.
///
/// A third class is an attribute that `load_df.p` accepts and the database
/// does not store (`CATEGORY`, `CAN-READ`, `CAN-WRITE`: the dump never has
/// them). Such an attribute is never a difference, so a change of it never
/// appears in a [`SchemaDiff`](super::SchemaDiff).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AttrClass {
    Logical,
    Physical,
    /// Read by the model and never stored by the database.
    NotStored,
}

impl AttrClass {
    /// The name that the JSON and the text output use.
    pub fn as_str(self) -> &'static str {
        match self {
            AttrClass::Logical => "logical",
            AttrClass::Physical => "physical",
            AttrClass::NotStored => "not stored",
        }
    }
}

/// One difference of one attribute. `old` and `new` are `.df` texts, ready to
/// print after the keyword; `None` is an attribute that the side does not set.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AttrChange {
    /// The `.df` keyword. An attribute that the model keeps as an opaque extra
    /// of a field has the upper case spelling of its name.
    pub keyword: String,
    pub class: AttrClass,
    pub old: Option<String>,
    pub new: Option<String>,
}

pub(crate) struct Row<T: 'static> {
    pub keyword: &'static str,
    pub class: AttrClass,
    pub get: fn(&T) -> Option<String>,
}

const fn logical<T>(keyword: &'static str, get: fn(&T) -> Option<String>) -> Row<T> {
    Row {
        keyword,
        class: AttrClass::Logical,
        get,
    }
}

const fn not_stored<T>(keyword: &'static str, get: fn(&T) -> Option<String>) -> Row<T> {
    Row {
        keyword,
        class: AttrClass::NotStored,
        get,
    }
}

const fn physical<T>(keyword: &'static str, get: fn(&T) -> Option<String>) -> Row<T> {
    Row {
        keyword,
        class: AttrClass::Physical,
        get,
    }
}

/// The attributes of a table. `NAME` is the spelling of the name: two names
/// that differ only in case are one object with this attribute changed.
pub(crate) static TABLE_ROWS: &[Row<Table>] = &[
    logical("NAME", |t| quoted(&t.display_name)),
    physical("AREA", |t| text(&t.area)),
    logical("DESCRIPTION", |t| text(&t.description)),
    logical("DUMP-NAME", |t| quoted(dump_name(t))),
    logical("FROZEN", |t| flag(t.frozen)),
    logical("HIDDEN", |t| flag(t.hidden)),
    logical("LABEL", |t| text(&t.label)),
    logical("VALEXP", |t| text(&t.valexp)),
    logical("VALMSG", |t| text(&t.valmsg)),
    logical("TABLE-TRIGGER", |t| triggers(&t.triggers)),
    not_stored("CATEGORY", |t| text(&t.category)),
    logical("MULTITENANT", |t| flag(t.multitenant)),
    physical("KEEP-DEFAULT-AREA", |t| flag(t.keep_default_area)),
    physical("BUFFER-POOL", |t| text(&t.buffer_pool)),
    physical("ENCRYPTION", |t| t.encryption.and_then(flag)),
    physical("CIPHER-NAME", |t| text(&t.cipher_name)),
];

/// The attributes of a field, the ones of its details included. The opaque
/// extras are compared apart (`field_extras`).
pub(crate) static FIELD_ROWS: &[Row<Field>] = &[
    logical("NAME", |f| quoted(&f.display_name)),
    logical("AS", |f| Some(type_name(&f.data_type))),
    logical("EXTENT", |f| number(f.extent)),
    logical("MANDATORY", |f| flag(f.mandatory)),
    logical("CASE-SENSITIVE", |f| flag(f.case_sensitive)),
    logical("FORMAT", |f| text(&f.format)),
    logical("LABEL", |f| text(&f.label)),
    logical("INITIAL", initial),
    logical("DESCRIPTION", |f| text(&f.description)),
    logical("DECIMALS", |f| number(f.decimals)),
    logical("POSITION", |f| number(f.position)),
    logical("ORDER", |f| number(f.order)),
    logical("MAX-WIDTH", max_width),
    logical("HELP", |f| text(&f.help)),
    logical("VALEXP", |f| text(&f.valexp)),
    logical("VALMSG", |f| text(&f.valmsg)),
    logical("COLUMN-LABEL", |f| text(&f.column_label)),
    logical("FIELD-TRIGGER", |f| triggers(f.triggers())),
    physical("LOB-AREA", |f| detail(f, |d| text(&d.lob_area))),
    physical("LOB-BYTES", |f| detail(f, |d| number(d.lob_bytes))),
    physical("LOB-SIZE", |f| detail(f, |d| text(&d.lob_size))),
    logical("CLOB-CODEPAGE", |f| detail(f, |d| text(&d.clob_codepage))),
    logical("CLOB-COLLATION", |f| detail(f, |d| text(&d.clob_collation))),
    logical("CLOB-TYPE", |f| detail(f, |d| number(d.clob_type))),
    logical("LABEL-SA", |f| detail(f, |d| text(&d.label_sa))),
    logical("COLUMN-LABEL-SA", |f| {
        detail(f, |d| text(&d.column_label_sa))
    }),
    logical("FORMAT-SA", |f| detail(f, |d| text(&d.format_sa))),
    logical("INITIAL-SA", |f| detail(f, |d| text(&d.initial_sa))),
    logical("HELP-SA", |f| detail(f, |d| text(&d.help_sa))),
    logical("VALMSG-SA", |f| detail(f, |d| text(&d.valmsg_sa))),
];

/// The attributes of an index. `INDEX-FIELD` is the whole field list, in order:
/// the order of the fields is part of the index.
pub(crate) static INDEX_ROWS: &[Row<Index>] = &[
    logical("NAME", |i| quoted(&i.display_name)),
    physical("AREA", |i| text(&i.area)),
    logical("DESCRIPTION", |i| text(&i.description)),
    logical("UNIQUE", |i| flag(i.unique)),
    logical("PRIMARY", |i| flag(i.primary)),
    logical("WORD", |i| flag(i.word)),
    logical("INACTIVE", |i| flag(i.inactive)),
    logical("IS-LOCAL", |i| flag(i.is_local)),
    logical("INDEX-FIELD", |i| index_fields(&i.fields)),
];

/// The attributes of a sequence. A bound that the `.df` writes as `?` is `None`.
pub(crate) static SEQUENCE_ROWS: &[Row<Sequence>] = &[
    logical("NAME", |s| quoted(&s.display_name)),
    logical("INITIAL", |s| number(s.initial)),
    logical("INCREMENT", |s| number(s.increment)),
    logical("MIN-VAL", |s| number(s.min_val)),
    logical("MAX-VAL", |s| number(s.max_val)),
    logical("CYCLE-ON-LIMIT", |s| flag(s.cycle_on_limit)),
];

/// The changes between two objects of one kind, in the order of the table.
/// `renamed` leaves out `NAME`: the rename is the change.
pub(crate) fn changes<T>(rows: &[Row<T>], a: &T, b: &T, renamed: bool) -> Vec<AttrChange> {
    let mut out = Vec::new();
    for row in rows {
        if (renamed && row.keyword == "NAME") || row.class == AttrClass::NotStored {
            continue;
        }
        let (old, new) = ((row.get)(a), (row.get)(b));
        if old != new {
            out.push(AttrChange {
                keyword: row.keyword.to_string(),
                class: row.class,
                old,
                new,
            });
        }
    }
    out
}

/// The changes of the attributes that the model keeps as opaque `(key, text)`
/// pairs. Keys are compared case-folded and listed in order of the key.
pub(crate) fn field_extras(a: &Field, b: &Field) -> Vec<AttrChange> {
    let (ea, eb) = (extras(a), extras(b));
    let mut out = Vec::new();
    for key in ea
        .keys()
        .chain(eb.keys())
        .filter(|key| !NOT_STORED_EXTRAS.contains(key))
        .collect::<std::collections::BTreeSet<_>>()
    {
        let (old, new) = (ea.get(key), eb.get(key));
        if old != new {
            out.push(AttrChange {
                keyword: key.to_ascii_uppercase(),
                class: AttrClass::Logical,
                old: old.cloned(),
                new: new.cloned(),
            });
        }
    }
    out
}

/// The keys of `Field::extras` that `load_df.p` accepts and the database does
/// not store (the model keeps them as extras; the dump never has them), and
/// `SQL-WIDTH`, which sets `MAX-WIDTH` instead of being stored (`max_width`).
/// Folded keys.
const NOT_STORED_EXTRAS: &[&str] = &["can-read", "can-write", "sql-width"];

/// The `MAX-WIDTH` that the database holds: a loaded `SQL-WIDTH` replaces it.
fn max_width(field: &Field) -> Option<String> {
    let sql = field
        .extras
        .iter()
        .rev()
        .find(|(key, _)| key.as_str() == "sql-width")
        .and_then(|(_, value)| value.trim().parse::<u64>().ok());
    sql.map(|n| n.to_string())
        .or_else(|| number(field.max_width))
}

/// A key with more than one text (a `.df` may repeat one) keeps them in file
/// order. The marker of a quoted `?` initial is part of `INITIAL`.
fn extras(field: &Field) -> BTreeMap<&str, String> {
    let marker = fold_atom(Field::INITIAL_QUOTED);
    let mut map: BTreeMap<&str, String> = BTreeMap::new();
    for (key, value) in &field.extras {
        if *key == marker {
            continue;
        }
        let entry = map.entry(key.as_ref()).or_default();
        if !entry.is_empty() {
            entry.push_str(", ");
        }
        entry.push_str(value);
    }
    map
}

/// A text as a `.df` writes it: in quotes, with a quote doubled.
pub(crate) fn quote(text: &str) -> String {
    let mut out = String::with_capacity(text.len() + 2);
    out.push('"');
    for ch in text.chars() {
        if ch == '"' {
            out.push('"');
        }
        out.push(ch);
    }
    out.push('"');
    out
}

/// The dump name that the database holds: the attribute, else the name of the
/// table as it was loaded. OpenEdge fills the attribute on load and `dump_df.p`
/// always writes it, so a `.df` with no `DUMP-NAME` and a dump of the same
/// table have one value.
fn dump_name(table: &Table) -> &str {
    table.dump_name.as_deref().unwrap_or(&table.display_name)
}

fn quoted(text: &str) -> Option<String> {
    Some(quote(text))
}

fn text(value: &Option<String>) -> Option<String> {
    value.as_deref().map(quote)
}

fn flag(value: bool) -> Option<String> {
    Some(if value { "yes" } else { "no" }.to_string())
}

fn number<N: std::fmt::Display>(value: Option<N>) -> Option<String> {
    value.map(|n| n.to_string())
}

fn detail(
    field: &Field,
    read: impl FnOnce(&crate::schema::FieldDetails) -> Option<String>,
) -> Option<String> {
    field.details.as_deref().and_then(read)
}

/// The `INITIAL` of a field. The bare `?` is the unknown value; a quoted `"?"`
/// is a string, and the two differ.
fn initial(field: &Field) -> Option<String> {
    let value = field.initial.as_deref()?;
    if field.initial_is_unknown() {
        return Some("?".to_string());
    }
    Some(quote(value))
}

fn type_name(ty: &SchemaType) -> String {
    match ty {
        SchemaType::Integer => "integer".to_string(),
        SchemaType::Int64 => "int64".to_string(),
        SchemaType::Decimal => "decimal".to_string(),
        SchemaType::Character => "character".to_string(),
        SchemaType::Longchar => "longchar".to_string(),
        SchemaType::Logical => "logical".to_string(),
        SchemaType::Date => "date".to_string(),
        SchemaType::Datetime => "datetime".to_string(),
        SchemaType::DatetimeTz => "datetime-tz".to_string(),
        SchemaType::Handle => "handle".to_string(),
        SchemaType::Raw => "raw".to_string(),
        SchemaType::Recid => "recid".to_string(),
        SchemaType::Rowid => "rowid".to_string(),
        SchemaType::Blob => "blob".to_string(),
        SchemaType::Clob => "clob".to_string(),
        SchemaType::Unknown(name) => name.to_string(),
        SchemaType::Error => "error".to_string(),
    }
}

/// All triggers of an object as one text, ordered by event: a trigger belongs
/// to its event, so the order a `.df` lists them in is not a difference.
fn triggers(list: &[Trigger]) -> Option<String> {
    if list.is_empty() {
        return None;
    }
    let mut sorted: Vec<&Trigger> = list.iter().collect();
    sorted.sort_by_key(|t| t.event.to_ascii_lowercase());
    let shown: Vec<String> = sorted.into_iter().map(trigger).collect();
    Some(shown.join("; "))
}

fn trigger(t: &Trigger) -> String {
    let mut out = format!(
        "{} {}",
        quote(&t.event),
        if t.overridable {
            "OVERRIDE"
        } else {
            "NO-OVERRIDE"
        }
    );
    if let Some(procedure) = &t.procedure {
        out.push_str(" PROCEDURE ");
        out.push_str(&quote(procedure));
    }
    if let Some(crc) = &t.crc {
        out.push_str(" CRC ");
        out.push_str(&quote(crc));
    }
    out
}

fn index_fields(fields: &[IndexField]) -> Option<String> {
    if fields.is_empty() {
        return None;
    }
    let shown: Vec<String> = fields
        .iter()
        .map(|f| {
            let mut out = quote(f.name.as_ref());
            out.push_str(if f.ascending {
                " ASCENDING"
            } else {
                " DESCENDING"
            });
            if f.abbreviated {
                out.push_str(" ABBREVIATED");
            }
            if f.unsorted {
                out.push_str(" UNSORTED");
            }
            out
        })
        .collect();
    Some(shown.join(", "))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::schema::FieldDetails;
    use oxabl_ast::Span;
    use oxabl_common::{FileId, FileSpan};

    fn span() -> FileSpan {
        FileSpan {
            file: FileId::new(0),
            span: Span { start: 0, end: 0 },
        }
    }

    /// The keyword whose row must read the value that the function changes.
    type Mutation<T> = (&'static str, fn(&mut T));

    fn keywords<T>(rows: &[Row<T>]) -> Vec<&'static str> {
        let mut out: Vec<&str> = rows.iter().map(|r| r.keyword).collect();
        out.sort_unstable();
        out
    }

    /// Each mutation changes one model value and names the keyword whose row
    /// must read it. The tests destructure each model struct, so a new public
    /// field fails the build, which is the cue to add a row and a mutation.
    fn expect_rows<T: Clone>(rows: &[Row<T>], base: &T, mutations: &[Mutation<T>]) {
        let mut seen: Vec<&str> = Vec::new();
        for (keyword, mutate) in mutations {
            let mut changed = base.clone();
            mutate(&mut changed);
            let row = rows
                .iter()
                .find(|row| row.keyword == *keyword)
                .unwrap_or_else(|| panic!("no row {keyword}"));
            assert_ne!(
                (row.get)(base),
                (row.get)(&changed),
                "the row {keyword} does not read the model field that the test changes"
            );
            seen.push(keyword);
        }
        seen.sort_unstable();
        seen.dedup();
        assert_eq!(
            seen,
            keywords(rows),
            "a row has no test line, or a test line has no row"
        );
    }

    #[test]
    fn every_field_of_a_table_has_a_row() {
        let table = Table::new("t", span());
        let Table {
            name: _,
            display_name: _,
            fields: _,
            indexes: _,
            area: _,
            description: _,
            dump_name: _,
            frozen: _,
            hidden: _,
            label: _,
            valexp: _,
            valmsg: _,
            triggers: _,
            category: _,
            multitenant: _,
            keep_default_area: _,
            buffer_pool: _,
            encryption: _,
            cipher_name: _,
            source: _,
        } = table.clone();
        let mutations: &[Mutation<Table>] = &[
            ("NAME", |t| t.display_name = "T".into()),
            ("AREA", |t| t.area = Some("x".into())),
            ("DESCRIPTION", |t| t.description = Some("x".into())),
            ("DUMP-NAME", |t| t.dump_name = Some("x".into())),
            ("FROZEN", |t| t.frozen = true),
            ("HIDDEN", |t| t.hidden = true),
            ("LABEL", |t| t.label = Some("x".into())),
            ("VALEXP", |t| t.valexp = Some("x".into())),
            ("VALMSG", |t| t.valmsg = Some("x".into())),
            ("TABLE-TRIGGER", |t| {
                t.triggers.push(Trigger {
                    event: "CREATE".into(),
                    procedure: Some("p.p".into()),
                    overridable: false,
                    crc: None,
                });
            }),
            ("CATEGORY", |t| t.category = Some("x".into())),
            ("MULTITENANT", |t| t.multitenant = true),
            ("KEEP-DEFAULT-AREA", |t| t.keep_default_area = true),
            ("BUFFER-POOL", |t| t.buffer_pool = Some("x".into())),
            ("ENCRYPTION", |t| t.encryption = Some(true)),
            ("CIPHER-NAME", |t| t.cipher_name = Some("x".into())),
        ];
        expect_rows(TABLE_ROWS, &table, mutations);
    }

    #[test]
    fn every_field_of_a_field_has_a_row() {
        let field = Field::new("f", SchemaType::Character, span());
        let Field {
            name: _,
            display_name: _,
            data_type: _,
            extent: _,
            mandatory: _,
            case_sensitive: _,
            format: _,
            label: _,
            initial: _,
            description: _,
            decimals: _,
            position: _,
            order: _,
            max_width: _,
            help: _,
            valexp: _,
            valmsg: _,
            column_label: _,
            details: _,
            extras: _,
            source: _,
        } = field.clone();
        let FieldDetails {
            triggers: _,
            lob_area: _,
            lob_bytes: _,
            lob_size: _,
            clob_codepage: _,
            clob_collation: _,
            clob_type: _,
            label_sa: _,
            column_label_sa: _,
            format_sa: _,
            initial_sa: _,
            help_sa: _,
            valmsg_sa: _,
        } = FieldDetails::default();
        fn details(f: &mut Field) -> &mut FieldDetails {
            f.details.get_or_insert_with(Box::default)
        }
        let mutations: &[Mutation<Field>] = &[
            ("NAME", |f| f.display_name = "F".into()),
            ("AS", |f| f.data_type = SchemaType::Integer),
            ("EXTENT", |f| f.extent = Some(3)),
            ("MANDATORY", |f| f.mandatory = true),
            ("CASE-SENSITIVE", |f| f.case_sensitive = true),
            ("FORMAT", |f| f.format = Some("x".into())),
            ("LABEL", |f| f.label = Some("x".into())),
            ("INITIAL", |f| f.initial = Some("x".into())),
            ("DESCRIPTION", |f| f.description = Some("x".into())),
            ("DECIMALS", |f| f.decimals = Some(2)),
            ("POSITION", |f| f.position = Some(2)),
            ("ORDER", |f| f.order = Some(2)),
            ("MAX-WIDTH", |f| f.max_width = Some(2)),
            ("HELP", |f| f.help = Some("x".into())),
            ("VALEXP", |f| f.valexp = Some("x".into())),
            ("VALMSG", |f| f.valmsg = Some("x".into())),
            ("COLUMN-LABEL", |f| f.column_label = Some("x".into())),
            ("FIELD-TRIGGER", |f| {
                details(f).triggers.push(Trigger {
                    event: "ASSIGN".into(),
                    procedure: None,
                    overridable: true,
                    crc: None,
                });
            }),
            ("LOB-AREA", |f| details(f).lob_area = Some("x".into())),
            ("LOB-BYTES", |f| details(f).lob_bytes = Some(9)),
            ("LOB-SIZE", |f| details(f).lob_size = Some("1M".into())),
            ("CLOB-CODEPAGE", |f| {
                details(f).clob_codepage = Some("x".into())
            }),
            ("CLOB-COLLATION", |f| {
                details(f).clob_collation = Some("x".into());
            }),
            ("CLOB-TYPE", |f| details(f).clob_type = Some(2)),
            ("LABEL-SA", |f| details(f).label_sa = Some("x".into())),
            ("COLUMN-LABEL-SA", |f| {
                details(f).column_label_sa = Some("x".into());
            }),
            ("FORMAT-SA", |f| details(f).format_sa = Some("x".into())),
            ("INITIAL-SA", |f| details(f).initial_sa = Some("x".into())),
            ("HELP-SA", |f| details(f).help_sa = Some("x".into())),
            ("VALMSG-SA", |f| details(f).valmsg_sa = Some("x".into())),
        ];
        expect_rows(FIELD_ROWS, &field, mutations);
    }

    #[test]
    fn every_field_of_an_index_and_a_sequence_has_a_row() {
        let index = Index::new("i", span());
        let Index {
            name: _,
            display_name: _,
            unique: _,
            primary: _,
            word: _,
            inactive: _,
            is_local: _,
            area: _,
            description: _,
            fields: _,
            source: _,
        } = index.clone();
        let mutations: &[Mutation<Index>] = &[
            ("NAME", |i| i.display_name = "I".into()),
            ("AREA", |i| i.area = Some("x".into())),
            ("DESCRIPTION", |i| i.description = Some("x".into())),
            ("UNIQUE", |i| i.unique = true),
            ("PRIMARY", |i| i.primary = true),
            ("WORD", |i| i.word = true),
            ("INACTIVE", |i| i.inactive = true),
            ("IS-LOCAL", |i| i.is_local = true),
            ("INDEX-FIELD", |i| {
                i.fields.push(IndexField {
                    name: fold_atom("f"),
                    display_name: "f".into(),
                    ascending: true,
                    abbreviated: false,
                    unsorted: false,
                });
            }),
        ];
        expect_rows(INDEX_ROWS, &index, mutations);

        let sequence = Sequence {
            name: fold_atom("s"),
            display_name: "s".into(),
            initial: None,
            increment: None,
            min_val: None,
            max_val: None,
            cycle_on_limit: false,
            source: span(),
        };
        let Sequence {
            name: _,
            display_name: _,
            initial: _,
            increment: _,
            min_val: _,
            max_val: _,
            cycle_on_limit: _,
            source: _,
        } = sequence.clone();
        let mutations: &[Mutation<Sequence>] = &[
            ("NAME", |s| s.display_name = "S".into()),
            ("INITIAL", |s| s.initial = Some(1)),
            ("INCREMENT", |s| s.increment = Some(1)),
            ("MIN-VAL", |s| s.min_val = Some(1)),
            ("MAX-VAL", |s| s.max_val = Some(1)),
            ("CYCLE-ON-LIMIT", |s| s.cycle_on_limit = true),
        ];
        expect_rows(SEQUENCE_ROWS, &sequence, mutations);
    }

    #[test]
    fn a_quoted_question_mark_initial_differs_from_the_unknown_value() {
        let mut unknown = Field::new("f", SchemaType::Character, span());
        unknown.initial = Some("?".into());
        let mut quoted_text = unknown.clone();
        quoted_text
            .extras
            .push((fold_atom(Field::INITIAL_QUOTED), String::new()));
        assert_eq!(initial(&unknown).as_deref(), Some("?"));
        assert_eq!(initial(&quoted_text).as_deref(), Some("\"?\""));
        assert!(field_extras(&unknown, &quoted_text).is_empty());
    }
}
