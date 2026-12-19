//! The layout table: for each kind of object, the attributes in the order that
//! the dump writes them and how each value is written.
//!
//! The place of a row comes from `fixtures/sp2k.df`, a dump of the Sports2000
//! database. A row that this fixture does not show takes its place from what
//! is known of the dump program, and waits for the dump of a synthetic schema
//! that holds every attribute. `PENDING_PR01` lists those rows, and
//! `docs/design/schema-print.md` shows them.

use crate::grammar::ObjectKind;
use crate::schema::{Field, Index, Sequence, Table};

use super::value::{AttrValue, Rendered, Style, is_keyword_text, render};

/// One attribute of the layout table.
pub(crate) struct Row {
    /// The keyword in upper case.
    pub keyword: &'static str,
    pub style: Style,
    /// The keyword that writes `false` for a flag, where the grammar has one.
    pub negative: Option<&'static str>,
}

const fn row(keyword: &'static str, style: Style) -> Row {
    Row {
        keyword,
        style,
        negative: None,
    }
}

const fn flag(keyword: &'static str, negative: Option<&'static str>) -> Row {
    Row {
        keyword,
        style: Style::Flag,
        negative,
    }
}

const fn skipped(keyword: &'static str, style: Style) -> Row {
    row(keyword, style)
}

use Style::{
    ExtraNumber, ExtraText, IndexField, Number, Quoted, TableTrigger, Trigger, Word, YesNo,
};

pub(crate) const TABLE_ROWS: &[Row] = &[
    row("AREA", Quoted),
    row("LABEL", Quoted),
    row("DESCRIPTION", Quoted),
    row("VALEXP", Quoted),
    row("VALMSG", Quoted),
    flag("FROZEN", None),
    flag("HIDDEN", None),
    row("CATEGORY", Quoted),
    row("MULTITENANT", YesNo),
    row("KEEP-DEFAULT-AREA", YesNo),
    row("BUFFER-POOL", Quoted),
    row("ENCRYPTION", YesNo),
    row("CIPHER-NAME", Quoted),
    row("DUMP-NAME", Quoted),
    row("TABLE-TRIGGER", TableTrigger),
    skipped("CAN-CREATE", Style::NotKept),
    skipped("CAN-DELETE", Style::NotKept),
    skipped("CAN-DUMP", Style::NotKept),
    skipped("CAN-LOAD", Style::NotKept),
    skipped("CAN-READ", Style::NotKept),
    skipped("CAN-WRITE", Style::NotKept),
    skipped("LABEL-SA", Style::NotKept),
    skipped("REPLICATION", Style::NotKept),
    skipped("VALMSG-SA", Style::NotKept),
];

pub(crate) const FIELD_ROWS: &[Row] = &[
    row("DESCRIPTION", Quoted),
    row("FORMAT", Quoted),
    row("FORMAT-SA", Quoted),
    row("INITIAL", Quoted),
    row("INITIAL-SA", Quoted),
    row("LABEL", Quoted),
    row("LABEL-SA", Quoted),
    row("POSITION", Number),
    row("SQL-WIDTH", ExtraNumber),
    row("MAX-WIDTH", Number),
    row("VIEW-AS", ExtraText),
    row("COLUMN-LABEL", Quoted),
    row("COLUMN-LABEL-SA", Quoted),
    row("VALEXP", Quoted),
    row("VALMSG", Quoted),
    row("VALMSG-SA", Quoted),
    row("HELP", Quoted),
    row("HELP-SA", Quoted),
    row("LENGTH", ExtraNumber),
    row("DECIMALS", Number),
    row("EXTENT", Number),
    row("LOB-AREA", Quoted),
    row("LOB-BYTES", Number),
    row("LOB-SIZE", Word),
    row("CLOB-CODEPAGE", Quoted),
    row("CLOB-COLLATION", Quoted),
    row("CLOB-TYPE", Number),
    row("CAN-READ", ExtraText),
    row("CAN-WRITE", ExtraText),
    row("ORDER", Number),
    flag("MANDATORY", Some("NULL-ALLOWED")),
    flag("CASE-SENSITIVE", Some("NOT-CASE-SENSITIVE")),
    row("FIELD-TRIGGER", Trigger),
    skipped("NULL-ALLOWED", Style::Inverse),
    skipped("NOT-CASE-SENSITIVE", Style::Inverse),
];

pub(crate) const INDEX_ROWS: &[Row] = &[
    row("AREA", Quoted),
    flag("UNIQUE", None),
    flag("INACTIVE", None),
    flag("PRIMARY", None),
    flag("WORD", None),
    flag("IS-LOCAL", None),
    row("DESCRIPTION", Quoted),
    row("INDEX-FIELD", IndexField),
    skipped("BUFFER-POOL", Style::NotKept),
];

pub(crate) const SEQUENCE_ROWS: &[Row] = &[
    row("INITIAL", Number),
    row("INCREMENT", Number),
    row("CYCLE-ON-LIMIT", YesNo),
    row("MIN-VAL", Number),
    row("MAX-VAL", Number),
];

/// The rows of `kind`. Empty for a kind with no attribute.
pub(crate) fn rows(kind: ObjectKind) -> &'static [Row] {
    match kind {
        ObjectKind::Table => TABLE_ROWS,
        ObjectKind::Field => FIELD_ROWS,
        ObjectKind::Index => INDEX_ROWS,
        ObjectKind::Sequence => SEQUENCE_ROWS,
        ObjectKind::Database | ObjectKind::Constraint | ObjectKind::Unknown => &[],
    }
}

/// The row of attribute `keyword` of `kind`, in any case.
pub(crate) fn row_for(kind: ObjectKind, keyword: &str) -> Option<&'static Row> {
    rows(kind)
        .iter()
        .find(|row| row.keyword.eq_ignore_ascii_case(keyword))
}

/// The object whose attributes are written.
#[derive(Clone, Copy)]
pub(crate) enum Subject<'a> {
    Table(&'a Table),
    Field(&'a Field),
    Index(&'a Index),
    Sequence(&'a Sequence),
}

impl Subject<'_> {
    pub(crate) fn kind(self) -> ObjectKind {
        match self {
            Subject::Table(_) => ObjectKind::Table,
            Subject::Field(_) => ObjectKind::Field,
            Subject::Index(_) => ObjectKind::Index,
            Subject::Sequence(_) => ObjectKind::Sequence,
        }
    }
}

/// One line of attributes of a directive.
pub(crate) struct Line {
    pub keyword: String,
    pub value: Option<String>,
    pub trailing_space: bool,
}

/// The attribute lines of `subject` in layout order: each row in its place,
/// then the attributes of a field that no row names, in their stored order.
pub(crate) fn attribute_lines(subject: Subject<'_>) -> Vec<Line> {
    let mut lines = Vec::new();
    for row in rows(subject.kind()) {
        for value in values(subject, row.keyword) {
            match render(row.style, &value) {
                Rendered::Skip => {}
                Rendered::Flag => lines.push(Line {
                    keyword: row.keyword.to_string(),
                    value: None,
                    trailing_space: false,
                }),
                Rendered::Value(text) => lines.push(Line {
                    keyword: row.keyword.to_string(),
                    value: Some(text),
                    trailing_space: row.style.trailing_space(),
                }),
            }
        }
    }
    if let Subject::Field(field) = subject {
        unnamed_extras(field, &mut lines);
    }
    lines
}

fn text(value: &Option<String>) -> Vec<AttrValue<'_>> {
    value.as_deref().map(AttrValue::Text).into_iter().collect()
}

fn number(value: Option<impl Into<i128>>) -> Vec<AttrValue<'static>> {
    value
        .map(|n| AttrValue::Integer(n.into()))
        .into_iter()
        .collect()
}

fn on(value: bool) -> Vec<AttrValue<'static>> {
    if value {
        vec![AttrValue::Flag(true)]
    } else {
        Vec::new()
    }
}

/// The model values of attribute `keyword` of `subject`: none when the model
/// holds nothing to write.
pub(crate) fn values<'a>(subject: Subject<'a>, keyword: &str) -> Vec<AttrValue<'a>> {
    match subject {
        Subject::Table(table) => table_values(table, keyword),
        Subject::Field(field) => field_values(field, keyword),
        Subject::Index(index) => index_values(index, keyword),
        Subject::Sequence(sequence) => sequence_values(sequence, keyword),
    }
}

fn table_values<'a>(t: &'a Table, keyword: &str) -> Vec<AttrValue<'a>> {
    match keyword {
        "AREA" => text(&t.area),
        "LABEL" => text(&t.label),
        "DESCRIPTION" => text(&t.description),
        "VALEXP" => text(&t.valexp),
        "VALMSG" => text(&t.valmsg),
        "FROZEN" => on(t.frozen),
        "HIDDEN" => on(t.hidden),
        "CATEGORY" => text(&t.category),
        "MULTITENANT" => on(t.multitenant),
        "KEEP-DEFAULT-AREA" => on(t.keep_default_area),
        "BUFFER-POOL" => text(&t.buffer_pool),
        "ENCRYPTION" => t.encryption.map(AttrValue::Flag).into_iter().collect(),
        "CIPHER-NAME" => text(&t.cipher_name),
        "DUMP-NAME" => text(&t.dump_name),
        "TABLE-TRIGGER" => t.triggers.iter().map(AttrValue::Trigger).collect(),
        _ => Vec::new(),
    }
}

fn field_values<'a>(f: &'a Field, keyword: &str) -> Vec<AttrValue<'a>> {
    match keyword {
        "DESCRIPTION" => text(&f.description),
        "FORMAT" => text(&f.format),
        "LABEL" => text(&f.label),
        "HELP" => text(&f.help),
        "VALEXP" => text(&f.valexp),
        "VALMSG" => text(&f.valmsg),
        "COLUMN-LABEL" => text(&f.column_label),
        "INITIAL" if f.initial_is_unknown() => vec![AttrValue::Unknown],
        "INITIAL" => text(&f.initial),
        "POSITION" => number(f.position),
        "MAX-WIDTH" => number(f.max_width),
        "DECIMALS" => number(f.decimals),
        "EXTENT" => number(f.extent),
        "ORDER" => number(f.order),
        "MANDATORY" => on(f.mandatory),
        "CASE-SENSITIVE" => on(f.case_sensitive),
        "FIELD-TRIGGER" => f.triggers().iter().map(AttrValue::Trigger).collect(),
        "SQL-WIDTH" | "VIEW-AS" | "LENGTH" | "CAN-READ" | "CAN-WRITE" => extras_named(f, keyword),
        _ if row_for(ObjectKind::Field, keyword).is_none() => extras_named(f, keyword),
        _ => detail_values(f, keyword),
    }
}

/// The attributes that few fields set (`Field::details`).
fn detail_values<'a>(f: &'a Field, keyword: &str) -> Vec<AttrValue<'a>> {
    let Some(d) = f.details.as_deref() else {
        return Vec::new();
    };
    match keyword {
        "LOB-AREA" => text(&d.lob_area),
        "LOB-BYTES" => number(d.lob_bytes),
        "LOB-SIZE" => text(&d.lob_size),
        "CLOB-CODEPAGE" => text(&d.clob_codepage),
        "CLOB-COLLATION" => text(&d.clob_collation),
        "CLOB-TYPE" => number(d.clob_type),
        "LABEL-SA" => text(&d.label_sa),
        "COLUMN-LABEL-SA" => text(&d.column_label_sa),
        "FORMAT-SA" => text(&d.format_sa),
        "INITIAL-SA" => text(&d.initial_sa),
        "HELP-SA" => text(&d.help_sa),
        "VALMSG-SA" => text(&d.valmsg_sa),
        _ => Vec::new(),
    }
}

fn index_values<'a>(i: &'a Index, keyword: &str) -> Vec<AttrValue<'a>> {
    match keyword {
        "AREA" => text(&i.area),
        "UNIQUE" => on(i.unique),
        "INACTIVE" => on(i.inactive),
        "PRIMARY" => on(i.primary),
        "WORD" => on(i.word),
        "IS-LOCAL" => on(i.is_local),
        "DESCRIPTION" => text(&i.description),
        "INDEX-FIELD" => i.fields.iter().map(AttrValue::IndexField).collect(),
        _ => Vec::new(),
    }
}

fn sequence_values<'a>(s: &'a Sequence, keyword: &str) -> Vec<AttrValue<'a>> {
    match keyword {
        "INITIAL" => number(s.initial),
        "INCREMENT" => number(s.increment),
        "CYCLE-ON-LIMIT" => vec![AttrValue::Flag(s.cycle_on_limit)],
        "MIN-VAL" => number(s.min_val),
        "MAX-VAL" => number(s.max_val),
        _ => Vec::new(),
    }
}

/// The marker that `INITIAL "?"` leaves in the extras: it is no attribute.
fn is_initial_marker(key: &str) -> bool {
    key.eq_ignore_ascii_case(Field::INITIAL_QUOTED)
}

fn extras_named<'a>(f: &'a Field, keyword: &str) -> Vec<AttrValue<'a>> {
    f.extras
        .iter()
        .filter(|(key, _)| key.as_str().eq_ignore_ascii_case(keyword))
        .map(|(_, value)| AttrValue::Text(value))
        .collect()
}

/// Whether an extra is written in the place of a row of the layout table.
fn has_extra_row(key: &str) -> bool {
    FIELD_ROWS.iter().any(|row| {
        matches!(row.style, ExtraNumber | ExtraText) && row.keyword.eq_ignore_ascii_case(key)
    })
}

/// The extras that no row of the table names: attributes that the grammar does
/// not know. A key that no word token can spell is not written.
fn unnamed_extras(field: &Field, lines: &mut Vec<Line>) {
    for (key, value) in &field.extras {
        let key: &str = key.as_ref();
        if is_initial_marker(key) || has_extra_row(key) || !is_keyword_text(key) {
            continue;
        }
        let keyword = key.to_ascii_uppercase();
        match render(Style::ExtraAuto, &AttrValue::Text(value)) {
            Rendered::Flag => lines.push(Line {
                keyword,
                value: None,
                trailing_space: false,
            }),
            Rendered::Value(text) => lines.push(Line {
                keyword,
                value: Some(text),
                trailing_space: false,
            }),
            Rendered::Skip => {}
        }
    }
}

/// The rows whose place in the dump is not shown by `fixtures/sp2k.df` in an
/// `ADD` directive. The first test below checks the list against the fixture,
/// so a row cannot stay pending after the fixture shows it, and a row cannot
/// be left out of the list. When the dump of the layout arrives, the
/// owner puts each row in its place and empties this list.
// pending OpenEdge confirmation (step PR01)
#[cfg(test)]
const PENDING_PR01: &[(ObjectKind, &str)] = &[
    (ObjectKind::Table, "LABEL"),
    (ObjectKind::Table, "FROZEN"),
    (ObjectKind::Table, "HIDDEN"),
    (ObjectKind::Table, "CATEGORY"),
    (ObjectKind::Table, "MULTITENANT"),
    (ObjectKind::Table, "KEEP-DEFAULT-AREA"),
    (ObjectKind::Table, "BUFFER-POOL"),
    (ObjectKind::Table, "ENCRYPTION"),
    (ObjectKind::Table, "CIPHER-NAME"),
    (ObjectKind::Field, "FORMAT-SA"),
    (ObjectKind::Field, "INITIAL-SA"),
    (ObjectKind::Field, "LABEL-SA"),
    (ObjectKind::Field, "SQL-WIDTH"),
    (ObjectKind::Field, "COLUMN-LABEL-SA"),
    (ObjectKind::Field, "VALMSG-SA"),
    (ObjectKind::Field, "HELP-SA"),
    (ObjectKind::Field, "LOB-AREA"),
    (ObjectKind::Field, "CLOB-CODEPAGE"),
    (ObjectKind::Field, "CLOB-COLLATION"),
    (ObjectKind::Field, "CLOB-TYPE"),
    (ObjectKind::Field, "CAN-READ"),
    (ObjectKind::Field, "CAN-WRITE"),
    (ObjectKind::Index, "INACTIVE"),
    (ObjectKind::Index, "IS-LOCAL"),
    (ObjectKind::Index, "DESCRIPTION"),
    (ObjectKind::Sequence, "MAX-VAL"),
];

#[cfg(test)]
mod tests {
    use super::*;
    use crate::grammar::attribute_keywords;
    use crate::tree::{Verb, inventory, parse_df_tree};
    use oxabl_common::FileId;

    const KINDS: [ObjectKind; 4] = [
        ObjectKind::Table,
        ObjectKind::Field,
        ObjectKind::Index,
        ObjectKind::Sequence,
    ];

    /// Each keyword of the grammar has a row, and no row has another keyword,
    /// so a new keyword in `grammar.rs` fails here until the layout places it.
    #[test]
    fn the_table_has_a_row_for_each_keyword_of_the_grammar() {
        for kind in KINDS {
            let mut grammar: Vec<&str> = attribute_keywords(kind).collect();
            let mut layout: Vec<&str> = rows(kind).iter().map(|row| row.keyword).collect();
            grammar.sort_unstable();
            layout.sort_unstable();
            assert_eq!(layout, grammar, "{}", kind.keyword());
        }
    }

    /// A pending row is one that the fixture's `ADD` directives do not show;
    /// every other row that the printer writes is shown.
    #[test]
    fn the_pending_list_is_what_the_sp2k_fixture_does_not_show() {
        let text = include_str!("../../fixtures/sp2k.df");
        let tree = parse_df_tree(text, FileId::new(1));
        let counts = inventory([&tree]);
        for kind in KINDS {
            for row in rows(kind) {
                if matches!(row.style, Style::NotKept | Style::Inverse) {
                    continue;
                }
                let shown = counts.attributes().any(|(verb, object, name, _)| {
                    verb == Verb::Add && object == kind && name == row.keyword
                });
                let pending = PENDING_PR01
                    .iter()
                    .any(|(k, keyword)| *k == kind && *keyword == row.keyword);
                assert_eq!(
                    pending,
                    !shown,
                    "{} {}: pending {pending}, shown in the fixture {shown}",
                    kind.keyword(),
                    row.keyword
                );
            }
        }
    }
}
