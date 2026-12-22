//! `[workspace.schema.classes]`: which fields of the schema hold sensitive data.

use std::collections::BTreeMap;

use crate::lint_severity::MATCH_OPTIONS;

/// A kind of sensitive data.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum FieldClass {
    /// Data about a person.
    Pii,
    /// A value that must stay secret, such as a key or a token.
    Secret,
    /// Money, accounts and payment cards.
    Financial,
    /// A value that signs someone in, such as a password.
    Credential,
}

impl FieldClass {
    pub const ALL: [FieldClass; 4] = [
        FieldClass::Pii,
        FieldClass::Secret,
        FieldClass::Financial,
        FieldClass::Credential,
    ];

    /// The key of the class in `oxabl.toml`.
    pub const fn name(self) -> &'static str {
        match self {
            FieldClass::Pii => "pii",
            FieldClass::Secret => "secret",
            FieldClass::Financial => "financial",
            FieldClass::Credential => "credential",
        }
    }
}

/// The classes of one field. A field can have more than one.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct ClassSet(u8);

impl ClassSet {
    pub fn insert(&mut self, class: FieldClass) {
        self.0 |= 1 << class as u8;
    }

    pub fn contains(self, class: FieldClass) -> bool {
        self.0 & (1 << class as u8) != 0
    }

    pub fn is_empty(self) -> bool {
        self.0 == 0
    }

    /// The names of the classes, such as `pii, financial`.
    pub fn names(self) -> String {
        let names: Vec<&str> = FieldClass::ALL
            .into_iter()
            .filter(|class| self.contains(*class))
            .map(FieldClass::name)
            .collect();
        names.join(", ")
    }
}

/// One part of a `Table.Field` pattern.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Part {
    Name(String),
    Glob(glob::Pattern),
}

impl Part {
    fn parse(text: &str) -> Result<Self, String> {
        if text.is_empty() {
            return Err("write the pattern as `Table.Field`".to_string());
        }
        if text.contains(['*', '?', '[']) {
            glob::Pattern::new(text)
                .map(Part::Glob)
                .map_err(|error| error.to_string())
        } else {
            Ok(Part::Name(text.to_string()))
        }
    }

    fn matches(&self, name: &str) -> bool {
        match self {
            Part::Name(own) => own.eq_ignore_ascii_case(name),
            Part::Glob(glob) => glob.matches_with(name, MATCH_OPTIONS),
        }
    }
}

/// A `Table.Field` pattern, with the pattern language of the table policy in
/// each part. It names no database.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FieldPattern {
    table: Part,
    field: Part,
}

impl FieldPattern {
    pub fn parse(text: &str) -> Result<Self, String> {
        let mut parts = text.trim().split('.');
        let (Some(table), Some(field), None) = (parts.next(), parts.next(), parts.next()) else {
            return Err("write the pattern as `Table.Field`, without the database".to_string());
        };
        Ok(FieldPattern {
            table: Part::parse(table)?,
            field: Part::parse(field)?,
        })
    }

    pub fn matches_table(&self, table: &str) -> bool {
        self.table.matches(table)
    }

    pub fn matches_field(&self, field: &str) -> bool {
        self.field.matches(field)
    }
}

/// The classified fields of the loaded schema: the patterns, resolved once
/// against its tables.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct FieldClasses {
    /// Table, then field, both in lower case.
    tables: BTreeMap<String, BTreeMap<String, ClassSet>>,
}

impl FieldClasses {
    pub fn insert(&mut self, table: &str, field: &str, class: FieldClass) {
        self.tables
            .entry(table.to_ascii_lowercase())
            .or_default()
            .entry(field.to_ascii_lowercase())
            .or_default()
            .insert(class);
    }

    /// Whether no field has a class.
    pub fn is_empty(&self) -> bool {
        self.tables.is_empty()
    }

    /// The classes of a field. `table` and `field` are full names with no
    /// database, in any letter case.
    pub fn of(&self, table: &str, field: &str) -> ClassSet {
        self.tables
            .get(&table.to_ascii_lowercase())
            .and_then(|fields| fields.get(&field.to_ascii_lowercase()))
            .copied()
            .unwrap_or_default()
    }

    /// The classified fields of a table, in lower case.
    pub fn of_table(&self, table: &str) -> impl Iterator<Item = (&str, ClassSet)> {
        self.tables
            .get(&table.to_ascii_lowercase())
            .into_iter()
            .flatten()
            .map(|(field, classes)| (field.as_str(), *classes))
    }
}
