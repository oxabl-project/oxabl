//! A canonical `.df` printer (`docs/design/schema-print.md`).
//!
//! It writes a [`Schema`] in the layout of the OpenEdge dump: the sequences in
//! the order they were added, then the tables by name, each with its fields by
//! `POSITION` and its indexes (the primary one first, then by name), the
//! attributes of each object in the order of the layout table (`layout.rs`),
//! the values quoted as the dump quotes them (`value.rs`) and the trailer
//! (`trailer.rs`). It writes what the model keeps and nothing else: comments,
//! `ADD DATABASE`, `ADD CONSTRAINT` and the attributes the model drops are not
//! in its output.
//!
//! The functions of one object end the text with a blank line, so the text of
//! several objects is their concatenation.

mod layout;
mod trailer;
mod value;

use crate::grammar::ObjectKind;
use crate::schema::{Field, Index, Schema, SchemaType, Sequence, Table, dump_name_order};

use self::layout::{Line, attribute_lines, row_for, rows, update_values};
use self::value::{Rendered, Style, is_keyword_text, quote, render};

pub(crate) use self::layout::Subject;

pub use self::trailer::{trailer, trailer_count, trailer_count_of_len};
pub use self::value::AttrValue;
pub(crate) use self::value::quote as quote_text;

/// The line end of a printed file.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum LineEnd {
    /// `\n`, as the dump writes it on Unix.
    #[default]
    Lf,
    /// `\r\n`.
    CrLf,
}

impl LineEnd {
    pub(crate) fn as_str(self) -> &'static str {
        match self {
            LineEnd::Lf => "\n",
            LineEnd::CrLf => "\r\n",
        }
    }
}

/// What [`print_schema`] writes besides the objects.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct PrintOptions {
    /// The code page of the trailer (`cpstream=`). `None` writes no trailer.
    pub codepage: Option<String>,
    /// The end of each line. A line break inside a value stays as the model
    /// holds it.
    pub line_end: LineEnd,
}

/// The attribute of a directive, written: the keyword and the text after it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AttrText {
    /// The keyword in upper case.
    pub keyword: String,
    /// The value as the `.df` writes it; `None` for a keyword with no value.
    pub value: Option<String>,
}

/// The object that a `DROP`, `RENAME` or `UPDATE` names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ObjectName<'a> {
    Table(&'a str),
    Field { table: &'a str, name: &'a str },
    Index { table: &'a str, name: &'a str },
    Sequence(&'a str),
}

/// The object that an `ADD` writes.
#[derive(Debug, Clone, Copy)]
pub enum AddObject<'a> {
    /// `ADD TABLE` with its own attributes; its fields and indexes are
    /// directives of their own.
    Table(&'a Table),
    Field {
        table: &'a Table,
        field: &'a Field,
    },
    Index {
        table: &'a Table,
        index: &'a Index,
    },
    Sequence(&'a Sequence),
}

/// A directive of a delta file.
#[derive(Debug, Clone)]
pub enum PrintDirective<'a> {
    Add(AddObject<'a>),
    Drop(ObjectName<'a>),
    Rename {
        from: ObjectName<'a>,
        to: &'a str,
    },
    /// An `UPDATE` with the attributes it sets, from [`attribute_text`].
    Update {
        object: ObjectName<'a>,
        attributes: Vec<AttrText>,
    },
    UpdatePrimaryIndex {
        table: &'a str,
        index: &'a str,
    },
    UpdateInactiveIndex {
        table: &'a str,
        index: &'a str,
    },
}

/// The text of the attribute `keyword` of an object of kind `object`, set to
/// `value`, as an `UPDATE` directive writes it. The same function writes the
/// attributes of the printed objects, so a delta and a dump cannot disagree.
///
/// `None` when the attribute cannot be written: the keyword is not one that
/// the model keeps for this kind, the value is not of the kind that the
/// attribute takes, or a flag is `false` where the grammar has no keyword for
/// it. `AttrValue::Unknown` writes `?`, which clears the attribute.
pub fn attribute_text(
    object: ObjectKind,
    keyword: &str,
    value: &AttrValue<'_>,
) -> Option<AttrText> {
    let row = row_for(object, keyword)?;
    let flag = |keyword: &str| AttrText {
        keyword: keyword.to_string(),
        value: None,
    };
    if matches!(row.style, value::Style::Inverse) && *value == AttrValue::Flag(true) {
        return Some(flag(row.keyword));
    }
    if *value == AttrValue::Flag(false)
        && let Some(negative) = row.negative
    {
        return Some(flag(negative));
    }
    match render(row.style, value) {
        Rendered::Skip => None,
        Rendered::Flag => Some(flag(row.keyword)),
        Rendered::Value(text) => Some(AttrText {
            keyword: row.keyword.to_string(),
            value: Some(text),
        }),
    }
}

/// The lines that make an `UPDATE` give attribute `keyword` of `subject` the
/// value that `subject` holds. An attribute that `subject` does not set is
/// cleared when the grammar has a way to write that: `?` for a text, `no` for
/// a `yes`/`no` value, the negative keyword of a flag, and `?` for the limit of
/// a sequence (`VALMSG` is the exception: `""`). `None` when no line can write it: a flag with no negative
/// keyword (`FROZEN`, `UNIQUE`), a number, or an attribute that the grammar
/// does not know. A trigger is not written here: the event of a removed
/// trigger needs the old object.
pub(crate) fn update_lines(subject: Subject<'_>, keyword: &str) -> Option<Vec<AttrText>> {
    let kind = subject.kind();
    let held = update_values(subject, keyword);
    if held.is_empty() {
        return cleared_text(kind, keyword).map(|text| vec![text]);
    }
    held.iter()
        .map(|value| value_line(kind, keyword, value))
        .collect()
}

/// The place of attribute `keyword` in the layout of `kind`: the order in
/// which a dump writes it. An attribute with no row (an unknown field
/// attribute) comes after every row.
pub(crate) fn layout_position(kind: ObjectKind, keyword: &str) -> usize {
    rows(kind)
        .iter()
        .position(|row| row.keyword.eq_ignore_ascii_case(keyword))
        .unwrap_or(usize::MAX)
}

fn value_line(kind: ObjectKind, keyword: &str, value: &AttrValue<'_>) -> Option<AttrText> {
    if row_for(kind, keyword).is_some() {
        return attribute_text(kind, keyword, value);
    }
    if kind != ObjectKind::Field || !is_keyword_text(keyword) {
        return None;
    }
    let keyword = keyword.to_ascii_uppercase();
    match render(Style::ExtraAuto, value) {
        Rendered::Flag => Some(AttrText {
            keyword,
            value: None,
        }),
        Rendered::Value(text) => Some(AttrText {
            keyword,
            value: Some(text),
        }),
        Rendered::Skip => None,
    }
}

fn cleared_text(kind: ObjectKind, keyword: &str) -> Option<AttrText> {
    let row = row_for(kind, keyword)?;
    let line = |keyword: &str, value: Option<&str>| AttrText {
        keyword: keyword.to_string(),
        value: value.map(str::to_string),
    };
    // The delta of `prodict/dump_inc.p` clears a validation message with `""`
    // and every other text with `?`.
    // pending OpenEdge confirmation (step DL10)
    if row.keyword == "VALMSG" {
        return Some(line(row.keyword, Some("\"\"")));
    }
    // pending OpenEdge confirmation (step DL09): a flag with no negative keyword
    // (`FROZEN`, `HIDDEN`, `UNIQUE`), a number and an unknown attribute are not
    // cleared by any directive that is known to load.
    match row.style {
        Style::Quoted | Style::Word => Some(line(row.keyword, Some("?"))),
        Style::YesNo => Some(line(row.keyword, Some("no"))),
        Style::Flag => row.negative.map(|negative| line(negative, None)),
        Style::Number
            if kind == ObjectKind::Sequence && matches!(row.keyword, "MIN-VAL" | "MAX-VAL") =>
        {
            Some(line(row.keyword, Some("?")))
        }
        _ => None,
    }
}

/// The tables of `schema` in the order of the dump: by name, in either case.
/// The names fold to upper case, so `tb` comes before `t_b` (step PR01).
pub(crate) fn tables_in_dump_order(schema: &Schema) -> Vec<&Table> {
    let mut tables: Vec<&Table> = schema.tables().map(|(_, table)| table).collect();
    tables.sort_by(|a, b| dump_name_order(a.name.as_str(), b.name.as_str()));
    tables
}

/// The fields of `table` in the order of the dump: by `POSITION`. A field with
/// no position comes last, and fields with one position keep the order of the
/// model.
pub(crate) fn fields_in_dump_order(table: &Table) -> Vec<&Field> {
    let mut fields: Vec<&Field> = table.fields.iter().collect();
    fields.sort_by_key(|field| field.position.unwrap_or(u32::MAX));
    fields
}

/// The indexes of `table` in the order of the dump: the primary index first,
/// then the others by name, in either case.
pub(crate) fn indexes_in_dump_order(table: &Table) -> Vec<&Index> {
    let mut indexes: Vec<&Index> = table.indexes.iter().collect();
    indexes.sort_by(|a, b| {
        (!a.primary)
            .cmp(&!b.primary)
            .then_with(|| dump_name_order(a.name.as_str(), b.name.as_str()))
    });
    indexes
}

/// The text of `schema`: the sequences in the order of the model, then each
/// table with its fields and indexes in the order of the dump
/// ([`tables_in_dump_order`], [`fields_in_dump_order`],
/// [`indexes_in_dump_order`]). The tables of the built-in metaschema are never
/// printed.
pub fn print_schema(schema: &Schema, options: &PrintOptions) -> String {
    let mut sink = Sink::new(options.line_end);
    for sequence in schema.sequences() {
        sink.sequence(sequence);
    }
    for table in tables_in_dump_order(schema) {
        sink.whole_table(table);
    }
    let mut text = sink.out;
    if let Some(codepage) = &options.codepage {
        let count = trailer_count(&text);
        text.push_str(&trailer(codepage, count, options.line_end));
    }
    text
}

/// `ADD TABLE` with its fields and then its indexes.
pub fn print_table(table: &Table) -> String {
    let mut sink = Sink::new(LineEnd::Lf);
    sink.whole_table(table);
    sink.out
}

/// `ADD FIELD` of `field` of `table`.
pub fn print_field(table: &Table, field: &Field) -> String {
    let mut sink = Sink::new(LineEnd::Lf);
    sink.field(table, field);
    sink.out
}

/// `ADD INDEX` of `index` of `table`.
pub fn print_index(table: &Table, index: &Index) -> String {
    let mut sink = Sink::new(LineEnd::Lf);
    sink.index(table, index);
    sink.out
}

/// `ADD SEQUENCE` of `sequence`.
pub fn print_sequence(sequence: &Sequence) -> String {
    let mut sink = Sink::new(LineEnd::Lf);
    sink.sequence(sequence);
    sink.out
}

/// One directive of a delta file, with a blank line after it.
pub fn print_directive(directive: &PrintDirective<'_>) -> String {
    print_directive_ended(directive, LineEnd::Lf)
}

/// As [`print_directive`], with the line end of the file it goes in.
pub fn print_directive_ended(directive: &PrintDirective<'_>, line_end: LineEnd) -> String {
    let mut sink = Sink::new(line_end);
    match directive {
        PrintDirective::Add(AddObject::Table(table)) => sink.table(table),
        PrintDirective::Add(AddObject::Field { table, field }) => sink.field(table, field),
        PrintDirective::Add(AddObject::Index { table, index }) => sink.index(table, index),
        PrintDirective::Add(AddObject::Sequence(sequence)) => sink.sequence(sequence),
        PrintDirective::Drop(object) => sink.directive(&format!("DROP {}", header(object)), &[]),
        PrintDirective::Rename { from, to } => sink.directive(&rename_header(from, to), &[]),
        PrintDirective::Update { object, attributes } => {
            let lines: Vec<Line> = attributes
                .iter()
                .map(|attribute| Line {
                    keyword: attribute.keyword.clone(),
                    value: attribute.value.clone(),
                    trailing_space: false,
                })
                .collect();
            sink.directive(&format!("UPDATE {}", header(object)), &lines);
        }
        PrintDirective::UpdatePrimaryIndex { table, index } => sink.directive(
            &format!("UPDATE PRIMARY INDEX {} ON {}", quote(index), quote(table)),
            &[],
        ),
        PrintDirective::UpdateInactiveIndex { table, index } => sink.directive(
            &format!("UPDATE INACTIVE INDEX {} OF {}", quote(index), quote(table)),
            &[],
        ),
    }
    sink.out
}

/// `TABLE "t"`, `FIELD "f" OF "t"`, `INDEX "i" ON "t"` or `SEQUENCE "s"`.
fn header(object: &ObjectName<'_>) -> String {
    match object {
        ObjectName::Table(name) => format!("TABLE {}", quote(name)),
        ObjectName::Field { table, name } => format!("FIELD {} OF {}", quote(name), quote(table)),
        ObjectName::Index { table, name } => format!("INDEX {} ON {}", quote(name), quote(table)),
        ObjectName::Sequence(name) => format!("SEQUENCE {}", quote(name)),
    }
}

/// The header of a `RENAME`: the index form puts `ON` after `TO`.
fn rename_header(from: &ObjectName<'_>, to: &str) -> String {
    let to = quote(to);
    match from {
        ObjectName::Table(name) => format!("RENAME TABLE {} TO {to}", quote(name)),
        ObjectName::Field { table, name } => {
            format!("RENAME FIELD {} OF {} TO {to}", quote(name), quote(table))
        }
        ObjectName::Index { table, name } => {
            format!("RENAME INDEX {} TO {to} ON {}", quote(name), quote(table))
        }
        ObjectName::Sequence(name) => format!("RENAME SEQUENCE {} TO {to}", quote(name)),
    }
}

/// The type word of an `AS` clause.
pub(crate) fn type_text(data_type: &SchemaType) -> &str {
    match data_type {
        SchemaType::Integer => "integer",
        SchemaType::Int64 => "int64",
        SchemaType::Decimal => "decimal",
        SchemaType::Character => "character",
        SchemaType::Longchar => "longchar",
        SchemaType::Logical => "logical",
        SchemaType::Date => "date",
        SchemaType::Datetime => "datetime",
        SchemaType::DatetimeTz => "datetime-tz",
        SchemaType::Handle => "handle",
        SchemaType::Raw => "raw",
        SchemaType::Recid => "recid",
        SchemaType::Rowid => "rowid",
        SchemaType::Blob => "blob",
        SchemaType::Clob => "clob",
        SchemaType::Unknown(word) => word.as_ref(),
        // A field that two files declare with different types has no type to
        // write; the word keeps the text loadable.
        SchemaType::Error => "unknown",
    }
}

/// The output text and its line end.
struct Sink {
    out: String,
    nl: &'static str,
}

impl Sink {
    fn new(line_end: LineEnd) -> Self {
        Sink {
            out: String::new(),
            nl: line_end.as_str(),
        }
    }

    /// A header line, its attribute lines and a blank line.
    fn directive(&mut self, header: &str, lines: &[Line]) {
        self.out.push_str(header);
        self.out.push_str(self.nl);
        for line in lines {
            self.out.push_str("  ");
            self.out.push_str(&line.keyword);
            if let Some(value) = &line.value {
                self.out.push(' ');
                self.out.push_str(value);
            }
            if line.trailing_space {
                self.out.push(' ');
            }
            self.out.push_str(self.nl);
        }
        self.out.push_str(self.nl);
    }

    fn sequence(&mut self, sequence: &Sequence) {
        let header = format!("ADD SEQUENCE {}", quote(&sequence.display_name));
        self.directive(&header, &attribute_lines(Subject::Sequence(sequence)));
    }

    /// A table, its fields and its indexes, in the order of the dump.
    fn whole_table(&mut self, table: &Table) {
        self.table(table);
        for field in fields_in_dump_order(table) {
            self.field(table, field);
        }
        for index in indexes_in_dump_order(table) {
            self.index(table, index);
        }
    }

    fn table(&mut self, table: &Table) {
        let header = format!("ADD TABLE {}", quote(&table.display_name));
        self.directive(&header, &attribute_lines(Subject::Table(table)));
    }

    fn field(&mut self, table: &Table, field: &Field) {
        let header = format!(
            "ADD FIELD {} OF {} AS {} ",
            quote(&field.display_name),
            quote(&table.display_name),
            type_text(&field.data_type)
        );
        self.directive(&header, &attribute_lines(Subject::Field(field)));
    }

    fn index(&mut self, table: &Table, index: &Index) {
        let header = format!(
            "ADD INDEX {} ON {} ",
            quote(&index.display_name),
            quote(&table.display_name)
        );
        self.directive(&header, &attribute_lines(Subject::Index(index)));
    }
}
