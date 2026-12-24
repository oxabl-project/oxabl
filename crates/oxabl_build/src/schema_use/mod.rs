//! The part of the database schema that a compile of a unit can read.
//!
//! The answer comes from the words of the source files and not from what oxabl
//! resolved, so a construct that oxabl does not understand cannot hide a table.
//! A word names a table, a field or a sequence by the rules that OpenEdge
//! 12.8.9 showed; `docs/design/build-tool/compile-key.md`, "The schema that a
//! unit uses", lists them. No compile key reads this yet.

mod comments;
mod escapes;
mod sources;
#[cfg(test)]
mod tests;

use std::borrow::Cow;
use std::collections::BTreeSet;

use comments::without_comments;
pub use sources::{Sources, sources};

/// The names of one connected database.
#[derive(Debug, Default, Clone)]
pub struct DatabaseNames {
    pub tables: Vec<TableNames>,
    pub sequences: Vec<String>,
}

#[derive(Debug, Default, Clone)]
pub struct TableNames {
    pub name: String,
    pub fields: Vec<String>,
    /// The ABL text of the schema that the compiler compiles into a unit that
    /// uses the table: validation expressions and view-as phrases.
    pub expressions: Vec<String>,
}

/// Why a unit must be keyed by the whole schema.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WholeSchema {
    /// A control byte: encrypted or UTF-16 text has no words to read.
    NotText,
    /// A preprocessor reference touches a part of a name, so the preprocessor
    /// can make a name that no file holds.
    JoinedName,
    /// A schema name is not ASCII, so the code page decides what matches it.
    NotAscii,
    /// An expression of the schema has a preprocessor reference.
    Expression,
    /// An octal escape spells a part of a name, a brace or another escape.
    Escape,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Namespace {
    Table,
    Field,
}

/// A database by its place in [`SchemaNames::new`], and a name in lower case.
pub type Name = (usize, String);

#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct SchemaUse {
    pub tables: BTreeSet<Name>,
    pub sequences: BTreeSet<Name>,
    /// The words that match more than one table, so that no compile resolves
    /// them. A schema change can leave one match, and then it resolves.
    pub ambiguous: BTreeSet<(usize, Namespace, String)>,
}

/// The names of the connected databases, ready for lookups.
#[derive(Debug)]
pub struct SchemaNames {
    databases: Vec<Database>,
}

#[derive(Debug)]
struct Database {
    /// Table names in lower case with their expressions, sorted by name.
    tables: Vec<(String, Vec<String>)>,
    /// Each field name in lower case with the index of its table, sorted.
    fields: Vec<(String, usize)>,
    sequences: BTreeSet<String>,
}

impl SchemaNames {
    pub fn new(databases: &[DatabaseNames]) -> Result<SchemaNames, WholeSchema> {
        let mut built = Vec::with_capacity(databases.len());
        for database in databases {
            built.push(Database::new(database)?);
        }
        Ok(SchemaNames { databases: built })
    }

    /// Whether `part` is inside a name of the schema, so that it can be a part
    /// of a name or of an abbreviation that the preprocessor joins.
    fn holds(&self, part: &str) -> bool {
        self.databases.iter().any(|database| {
            database.tables.iter().any(|(name, _)| name.contains(part))
                || database.fields.iter().any(|(name, _)| name.contains(part))
                || database.sequences.iter().any(|name| name.contains(part))
        })
    }
}

impl Database {
    fn new(names: &DatabaseNames) -> Result<Database, WholeSchema> {
        let lower = |name: &String| match name.is_ascii() {
            true => Ok(name.to_ascii_lowercase()),
            false => Err(WholeSchema::NotAscii),
        };
        let mut tables = Vec::with_capacity(names.tables.len());
        for table in &names.tables {
            tables.push((lower(&table.name)?, table));
        }
        tables.sort_by(|a, b| a.0.cmp(&b.0));
        let mut fields = Vec::new();
        for (index, (_, table)) in tables.iter().enumerate() {
            for field in &table.fields {
                fields.push((lower(field)?, index));
            }
        }
        fields.sort();
        Ok(Database {
            tables: tables
                .into_iter()
                .map(|(name, table)| (name, table.expressions.clone()))
                .collect(),
            fields,
            sequences: names
                .sequences
                .iter()
                .map(lower)
                .collect::<Result<_, _>>()?,
        })
    }

    /// The table of an exact name, else every table that the word abbreviates,
    /// at most two.
    fn tables_of(&self, word: &str) -> Matches {
        let first = self
            .tables
            .partition_point(|(name, _)| name.as_str() < word);
        let mut matches = Matches::None;
        for (index, (name, _)) in self.tables.iter().enumerate().skip(first) {
            if !name.starts_with(word) {
                break;
            }
            matches.add(index);
            // An exact name is the first of its prefix range.
            if name == word || matches == Matches::Many {
                return if name == word {
                    Matches::One(index)
                } else {
                    matches
                };
            }
        }
        matches
    }

    /// The tables with a field that the word names or abbreviates. An exact
    /// name does not win here: OpenEdge refuses `LIKE zone` when one table has
    /// `zone` and another has `zonea`.
    fn field_tables_of(&self, word: &str) -> Matches {
        let first = self
            .fields
            .partition_point(|(name, _)| name.as_str() < word);
        let mut matches = Matches::None;
        for (name, index) in &self.fields[first..] {
            if !name.starts_with(word) || matches == Matches::Many {
                break;
            }
            matches.add(*index);
        }
        matches
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Matches {
    None,
    One(usize),
    Many,
}

impl Matches {
    fn add(&mut self, table: usize) {
        *self = match *self {
            Matches::None => Matches::One(table),
            Matches::One(seen) if seen == table => Matches::One(seen),
            _ => Matches::Many,
        };
    }
}

/// The part of the schema that the source files `texts` can name: the unit,
/// every include and class file of its closure, as they are on disk, so that
/// each branch of an `&IF` counts. A comment counts only when a compile may
/// read it.
pub fn schema_use<'a>(
    names: &SchemaNames,
    texts: impl IntoIterator<Item = &'a [u8]>,
) -> Result<SchemaUse, WholeSchema> {
    let mut words = BTreeSet::new();
    for text in texts {
        add_words(names, &without_comments(text), &mut words)?;
    }
    let mut used = SchemaUse::default();
    // The expressions of each new table bring words, which can bring tables.
    let mut read = BTreeSet::new();
    let mut fresh = words.clone();
    while !fresh.is_empty() {
        for word in &fresh {
            resolve(names, word, &mut used);
        }
        let mut found = BTreeSet::new();
        for (database, table) in &used.tables {
            if !read.insert((*database, table.clone())) {
                continue;
            }
            let tables = &names.databases[*database].tables;
            let index = tables.partition_point(|(name, _)| name < table);
            assert_eq!(&tables[index].0, table, "a used table is in the schema");
            for expression in &tables[index].1 {
                if expression.contains('{') {
                    return Err(WholeSchema::Expression);
                }
                add_words(names, expression.as_bytes(), &mut found)?;
            }
        }
        fresh = found.difference(&words).cloned().collect();
        words.extend(fresh.iter().cloned());
    }
    Ok(used)
}

fn resolve(names: &SchemaNames, word: &str, used: &mut SchemaUse) {
    for (database, schema) in names.databases.iter().enumerate() {
        for (namespace, matches) in [
            (Namespace::Table, schema.tables_of(word)),
            (Namespace::Field, schema.field_tables_of(word)),
        ] {
            match matches {
                Matches::None => {}
                Matches::One(table) => {
                    used.tables
                        .insert((database, schema.tables[table].0.clone()));
                }
                Matches::Many => {
                    used.ambiguous
                        .insert((database, namespace, word.to_string()));
                }
            }
        }
        // OpenEdge does not abbreviate a sequence name.
        if schema.sequences.contains(word) {
            used.sequences.insert((database, word.to_string()));
        }
    }
}

fn is_name_byte(byte: u8) -> bool {
    byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'#' | b'$' | b'%' | b'&')
}

/// Adds the words of `text`, and those that the compiler reads from its
/// digraphs and escapes (`~`, and `\` on UNIX). An escape inside a name, also
/// before a line break, joins the parts; `~t`, `~n` and `~r` are white space.
fn add_words(
    names: &SchemaNames,
    text: &[u8],
    words: &mut BTreeSet<String>,
) -> Result<(), WholeSchema> {
    if text
        .iter()
        .any(|&byte| byte < 0x20 && !matches!(byte, b'\t' | b'\n' | b'\r' | 0x0c))
    {
        return Err(WholeSchema::NotText);
    }
    let plain = escapes::without_digraphs(text);
    if escapes::spells_a_byte(&plain) {
        return Err(WholeSchema::Escape);
    }
    scan(names, text, words)?;
    if let Cow::Owned(plain) = &plain {
        scan(names, plain, words)?;
    }
    if !plain.iter().copied().any(escapes::is_escape) {
        return Ok(());
    }
    scan(names, &escapes::joined(&plain), words)?;
    scan(names, &escapes::joined(&escapes::spaced(&plain)), words)
}

fn scan(names: &SchemaNames, text: &[u8], words: &mut BTreeSet<String>) -> Result<(), WholeSchema> {
    let mut start = 0;
    let mut lower = String::new();
    for end in 0..=text.len() {
        if end < text.len() && is_name_byte(text[end]) {
            continue;
        }
        let run = &text[start..end];
        let before = start.checked_sub(1).map(|at| text[at]);
        let after = text.get(end).copied();
        start = end + 1;
        // `{&a}{&b}` joins two values with no text of its own.
        if run.is_empty() {
            if before == Some(b'}') && after == Some(b'{') {
                return Err(WholeSchema::JoinedName);
            }
            continue;
        }
        lower.clear();
        lower.extend(
            run.iter()
                .map(|&byte| char::from(byte.to_ascii_lowercase())),
        );
        if (before == Some(b'}') || after == Some(b'{')) && names.holds(&lower) {
            return Err(WholeSchema::JoinedName);
        }
        // A name starts with a letter; `-customer.number` negates a field.
        let word = lower.trim_start_matches(|c: char| !c.is_ascii_alphabetic());
        if !word.is_empty() && !words.contains(word) {
            words.insert(word.to_string());
        }
    }
    Ok(())
}
