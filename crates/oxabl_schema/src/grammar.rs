//! The grammar facts that the model parser and the syntax tree share, so that
//! the two cannot disagree: where a directive starts, and which words start an
//! attribute of each kind of object.

use crate::token::TokKind;

/// Top-level directive keywords. A `Word` of one of these at the start of a
/// line ends the directive before it.
pub(crate) const DIRECTIVE_KEYWORDS: &[&str] = &["ADD", "UPDATE", "CHANGE", "DROP", "RENAME"];

/// Whether a token starts a directive (or the trailer): an annotation, a `.`
/// at the start of a line, or a directive keyword at the start of a line.
/// `text` is the token's text.
pub(crate) fn starts_directive(kind: TokKind, line_start: bool, text: &str) -> bool {
    match kind {
        TokKind::Annotation => true,
        TokKind::Dot => line_start,
        TokKind::Word => {
            line_start
                && DIRECTIVE_KEYWORDS
                    .iter()
                    .any(|keyword| text.eq_ignore_ascii_case(keyword))
        }
        _ => false,
    }
}

/// An attribute keyword of a directive.
pub(crate) struct AttributeSpec {
    /// The keyword in upper case.
    pub name: &'static str,
    /// Whether the model keeps the value of this attribute of an `ADD`
    /// directive in a typed field. A value that goes to `Field::extras`, or
    /// that the parser drops, is not read.
    pub read: bool,
}

const fn read(name: &'static str) -> AttributeSpec {
    AttributeSpec { name, read: true }
}

const fn unread(name: &'static str) -> AttributeSpec {
    AttributeSpec { name, read: false }
}

pub(crate) const TABLE_ATTRIBUTES: &[AttributeSpec] = &[
    read("AREA"),
    read("BUFFER-POOL"),
    read("CATEGORY"),
    read("CIPHER-NAME"),
    read("DESCRIPTION"),
    read("DUMP-NAME"),
    read("ENCRYPTION"),
    read("FROZEN"),
    read("HIDDEN"),
    read("KEEP-DEFAULT-AREA"),
    read("LABEL"),
    read("MULTITENANT"),
    read("TABLE-TRIGGER"),
    read("VALEXP"),
    read("VALMSG"),
    unread("CAN-CREATE"),
    unread("CAN-DELETE"),
    unread("CAN-DUMP"),
    unread("CAN-LOAD"),
    unread("CAN-READ"),
    unread("CAN-WRITE"),
    unread("LABEL-SA"),
    unread("REPLICATION"),
    unread("VALMSG-SA"),
];

pub(crate) const FIELD_ATTRIBUTES: &[AttributeSpec] = &[
    read("CASE-SENSITIVE"),
    read("CLOB-CODEPAGE"),
    read("CLOB-COLLATION"),
    read("CLOB-TYPE"),
    read("COLUMN-LABEL"),
    read("COLUMN-LABEL-SA"),
    read("DECIMALS"),
    read("DESCRIPTION"),
    read("EXTENT"),
    read("FIELD-TRIGGER"),
    read("FORMAT"),
    read("FORMAT-SA"),
    read("HELP"),
    read("HELP-SA"),
    read("INITIAL"),
    read("INITIAL-SA"),
    read("LABEL"),
    read("LABEL-SA"),
    read("LOB-AREA"),
    read("LOB-BYTES"),
    read("LOB-SIZE"),
    read("MANDATORY"),
    read("MAX-WIDTH"),
    read("NOT-CASE-SENSITIVE"),
    read("NULL-ALLOWED"),
    read("ORDER"),
    read("POSITION"),
    read("VALEXP"),
    read("VALMSG"),
    read("VALMSG-SA"),
    unread("CAN-READ"),
    unread("CAN-WRITE"),
    unread("LENGTH"),
    unread("SQL-WIDTH"),
    unread("VIEW-AS"),
];

pub(crate) const INDEX_ATTRIBUTES: &[AttributeSpec] = &[
    read("AREA"),
    read("DESCRIPTION"),
    read("INACTIVE"),
    read("INDEX-FIELD"),
    read("IS-LOCAL"),
    read("PRIMARY"),
    read("UNIQUE"),
    read("WORD"),
    unread("BUFFER-POOL"),
];

pub(crate) const SEQUENCE_ATTRIBUTES: &[AttributeSpec] = &[
    read("CYCLE-ON-LIMIT"),
    read("INCREMENT"),
    read("INITIAL"),
    read("MAX-VAL"),
    read("MIN-VAL"),
];

/// A kind of object a directive names.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum ObjectKind {
    Database,
    Table,
    Field,
    Index,
    Sequence,
    Constraint,
    /// A word that no object keyword matches, or no word.
    Unknown,
}

impl ObjectKind {
    /// The keyword that names this kind, in upper case.
    #[must_use]
    pub fn keyword(self) -> &'static str {
        match self {
            ObjectKind::Database => "DATABASE",
            ObjectKind::Table => "TABLE",
            ObjectKind::Field => "FIELD",
            ObjectKind::Index => "INDEX",
            ObjectKind::Sequence => "SEQUENCE",
            ObjectKind::Constraint => "CONSTRAINT",
            ObjectKind::Unknown => "UNKNOWN",
        }
    }

    /// The kind that a word names, in any case.
    pub(crate) fn from_word(word: &str) -> ObjectKind {
        const KINDS: [ObjectKind; 6] = [
            ObjectKind::Database,
            ObjectKind::Table,
            ObjectKind::Field,
            ObjectKind::Index,
            ObjectKind::Sequence,
            ObjectKind::Constraint,
        ];
        KINDS
            .into_iter()
            .find(|kind| word.eq_ignore_ascii_case(kind.keyword()))
            .unwrap_or(ObjectKind::Unknown)
    }

    /// The attribute keywords of this kind. Empty for a kind with none.
    pub(crate) fn attributes(self) -> &'static [AttributeSpec] {
        match self {
            ObjectKind::Table => TABLE_ATTRIBUTES,
            ObjectKind::Field => FIELD_ATTRIBUTES,
            ObjectKind::Index => INDEX_ATTRIBUTES,
            ObjectKind::Sequence => SEQUENCE_ATTRIBUTES,
            ObjectKind::Database | ObjectKind::Constraint | ObjectKind::Unknown => &[],
        }
    }

    /// The spec of an attribute word of this kind, in any case.
    pub(crate) fn attribute(self, word: &str) -> Option<&'static AttributeSpec> {
        self.attributes()
            .iter()
            .find(|spec| word.eq_ignore_ascii_case(spec.name))
    }
}

/// The attribute keywords of `kind` in upper case, in the order of the lists
/// above. Empty for a kind that has none (a database, a constraint, an unknown
/// kind). A client that completes a directive reads this list.
pub fn attribute_keywords(kind: ObjectKind) -> impl Iterator<Item = &'static str> {
    kind.attributes().iter().map(|spec| spec.name)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::{ParseOutcome, parse_df};
    use oxabl_common::FileId;

    /// The text of one `ADD` directive of `kind` with `preface` and then the
    /// attribute `name` with a value that the model can read.
    fn directive(kind: ObjectKind, preface: &str, name: &str) -> String {
        let header = match kind {
            ObjectKind::Table => "ADD TABLE \"t\"",
            ObjectKind::Field => "ADD FIELD \"f\" OF \"t\" AS integer",
            ObjectKind::Index => "ADD INDEX \"i\" ON \"t\"",
            _ => "ADD SEQUENCE \"s\"",
        };
        let value = match name {
            "INDEX-FIELD" => " \"f\" DESCENDING",
            "CYCLE-ON-LIMIT" => " yes",
            "DECIMALS" | "EXTENT" | "MAX-WIDTH" | "ORDER" | "POSITION" | "INITIAL"
            | "INCREMENT" | "MIN-VAL" | "MAX-VAL" | "LOB-BYTES" | "CLOB-TYPE" => " 5",
            "ENCRYPTION" => " yes",
            "MANDATORY" | "CASE-SENSITIVE" | "NOT-CASE-SENSITIVE" | "NULL-ALLOWED" | "FROZEN"
            | "HIDDEN" | "INACTIVE" | "PRIMARY" | "UNIQUE" | "WORD" | "IS-LOCAL"
            | "MULTITENANT" | "KEEP-DEFAULT-AREA" => "",
            _ => " \"x\"",
        };
        format!("{header}\n  {preface}\n  {name}{value}\n")
    }

    /// The typed records of an outcome, with the opaque extras of fields left
    /// out.
    fn typed(mut outcome: ParseOutcome) -> String {
        for pending in &mut outcome.fields {
            pending.field.extras.clear();
        }
        format!(
            "{:?} {:?} {:?} {:?}",
            outcome.tables, outcome.fields, outcome.indexes, outcome.sequences
        )
    }

    /// The `read` flag of each attribute says what the parser does: a read
    /// attribute changes the model, and an attribute that is not read changes
    /// no typed record.
    #[test]
    fn the_read_flag_tells_what_the_parser_keeps() {
        let kinds = [
            ObjectKind::Table,
            ObjectKind::Field,
            ObjectKind::Index,
            ObjectKind::Sequence,
        ];
        for kind in kinds {
            for spec in kind.attributes() {
                let preface = match spec.name {
                    "NOT-CASE-SENSITIVE" => "CASE-SENSITIVE",
                    "NULL-ALLOWED" => "MANDATORY",
                    _ => "",
                };
                let with = typed(parse_df(
                    &directive(kind, preface, spec.name),
                    FileId::new(1),
                ));
                let base_text = directive(kind, preface, "ZZ-NOT-AN-ATTRIBUTE");
                let base = typed(parse_df(&base_text, FileId::new(1)));
                if spec.read {
                    assert_ne!(
                        with,
                        base,
                        "{} {} is marked read and changes no record",
                        kind.keyword(),
                        spec.name
                    );
                } else {
                    // The unknown word shifts no span: it comes after the name.
                    assert_eq!(
                        with,
                        base,
                        "{} {} is marked unread and changes a record",
                        kind.keyword(),
                        spec.name
                    );
                }
            }
        }
    }

    #[test]
    fn attribute_names_are_upper_case_and_unique_within_a_kind() {
        for kind in [
            ObjectKind::Table,
            ObjectKind::Field,
            ObjectKind::Index,
            ObjectKind::Sequence,
        ] {
            let mut seen = std::collections::HashSet::new();
            for spec in kind.attributes() {
                assert_eq!(spec.name, spec.name.to_ascii_uppercase());
                assert!(seen.insert(spec.name), "{} twice", spec.name);
            }
        }
    }

    #[test]
    fn attribute_keywords_list_each_kind_and_nothing_for_the_others() {
        let fields: Vec<&str> = attribute_keywords(ObjectKind::Field).collect();
        assert_eq!(fields.len(), FIELD_ATTRIBUTES.len());
        assert!(fields.contains(&"INITIAL"));
        assert!(attribute_keywords(ObjectKind::Table).any(|word| word == "DUMP-NAME"));
        assert!(attribute_keywords(ObjectKind::Index).any(|word| word == "INDEX-FIELD"));
        assert!(attribute_keywords(ObjectKind::Sequence).any(|word| word == "MAX-VAL"));
        assert_eq!(attribute_keywords(ObjectKind::Constraint).count(), 0);
        assert_eq!(attribute_keywords(ObjectKind::Unknown).count(), 0);
    }
}
