//! The part of the database schema that a compile of a unit can read.
//!
//! The answer comes from the words of the source files and not from what oxabl
//! resolved, so a construct that oxabl does not understand cannot hide a table.
//! A word names a table, a field or a sequence by the rules that OpenEdge
//! 12.8.9 showed; `docs/design/build-tool/compile-key.md`, "The schema that a
//! unit uses", lists them. `key/schema_key.rs` puts the answer in the compile key.

mod comments;
mod escapes;
mod files;
mod references;
mod sources;
#[cfg(test)]
mod tests;

use std::borrow::Cow;
use std::collections::BTreeSet;

use files::Hits;
pub use files::{FileUse, FileWords, ValueEnds, file_words};
pub use sources::{Sources, sources};

/// The names of one connected database.
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct DatabaseNames {
    pub tables: Vec<TableNames>,
    pub sequences: Vec<String>,
}

#[derive(Debug, Default, Clone, PartialEq, Eq)]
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
    /// The preprocessor can make a name that no part of the answer covers: two
    /// references touch, an escape stands between a name and a reference, or a
    /// value can end in an escape.
    JoinedName,
    /// A schema name is not ASCII, so the code page decides what matches it.
    NotAscii,
    /// An expression of the schema has a preprocessor reference.
    Expression,
    /// An octal escape spells a part of a name, a brace or another escape.
    Escape,
    /// A reference to a name that the compiler defines: its value is in no file.
    BuiltIn,
}

impl WholeSchema {
    const ALL: [WholeSchema; 6] = [
        WholeSchema::NotText,
        WholeSchema::JoinedName,
        WholeSchema::NotAscii,
        WholeSchema::Expression,
        WholeSchema::Escape,
        WholeSchema::BuiltIn,
    ];

    /// The code that the store holds; 0 stands for the words of a file.
    pub fn code(self) -> u8 {
        self as u8 + 1
    }

    pub fn from_code(code: u8) -> Option<Self> {
        WholeSchema::ALL
            .get(usize::from(code.checked_sub(1)?))
            .copied()
    }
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
    /// The parts of names that touch a reference. The word that the
    /// preprocessor makes holds its part, so each table and sequence that holds
    /// one is in `tables` or `sequences`.
    pub parts: BTreeSet<String>,
}

/// The names of the connected databases, ready for lookups.
#[derive(Debug)]
pub struct SchemaNames {
    databases: Vec<Database>,
}

#[derive(Debug)]
struct Database {
    /// Table names in lower case, sorted.
    tables: Vec<String>,
    /// What the expressions of each table name, in the order of `tables`.
    expressions: Vec<Result<Hits, WholeSchema>>,
    /// Each field name in lower case with the index of its table, sorted.
    fields: Vec<(String, usize)>,
    sequences: BTreeSet<String>,
}

impl SchemaNames {
    pub fn new(databases: &[DatabaseNames]) -> Result<SchemaNames, WholeSchema> {
        let mut built = Vec::with_capacity(databases.len());
        let mut texts = Vec::with_capacity(databases.len());
        for database in databases {
            let (names, expressions) = Database::new(database)?;
            built.push(names);
            texts.push(expressions);
        }
        let mut names = SchemaNames { databases: built };
        // An expression can name a table of any database.
        for (database, tables) in texts.iter().enumerate() {
            let hits = tables.iter().map(|texts| expression_hits(&names, texts));
            names.databases[database].expressions = hits.collect();
        }
        Ok(names)
    }
}

impl Database {
    /// The names, and the expressions of each table in the order of `tables`.
    fn new(names: &DatabaseNames) -> Result<(Database, Vec<&[String]>), WholeSchema> {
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
        let expressions = tables
            .iter()
            .map(|(_, table)| table.expressions.as_slice())
            .collect();
        let database = Database {
            tables: tables.into_iter().map(|(name, _)| name).collect(),
            expressions: Vec::new(),
            fields,
            sequences: names
                .sequences
                .iter()
                .map(lower)
                .collect::<Result<_, _>>()?,
        };
        Ok((database, expressions))
    }

    /// The tables whose name or a field name holds `part`.
    fn tables_holding<'a>(&'a self, part: &'a str) -> impl Iterator<Item = usize> + 'a {
        let by_name = self
            .tables
            .iter()
            .enumerate()
            .filter(move |(_, name)| name.contains(part))
            .map(|(index, _)| index);
        let by_field = self
            .fields
            .iter()
            .filter(move |(name, _)| name.contains(part))
            .map(|(_, index)| *index);
        by_name.chain(by_field)
    }

    /// The table of an exact name, else every table that the word abbreviates,
    /// at most two.
    fn tables_of(&self, word: &str) -> Matches {
        let first = self.tables.partition_point(|name| name.as_str() < word);
        let mut matches = Matches::None;
        for (index, name) in self.tables.iter().enumerate().skip(first) {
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
/// and every include and class of its closure that [`sources`] lists, so that
/// each branch of an `&IF` counts. A comment counts only when a compile may
/// read it. A caller with many units takes the two steps itself
/// ([`file_words`], [`SchemaNames::unit_use`]).
pub fn schema_use<'a>(
    names: &SchemaNames,
    texts: impl IntoIterator<Item = &'a [u8]>,
) -> Result<SchemaUse, WholeSchema> {
    let mut files = Vec::new();
    for text in texts {
        files.push(names.file_use(&file_words(text)?));
    }
    names.unit_use(&files)
}

fn expression_hits(names: &SchemaNames, texts: &[String]) -> Result<Hits, WholeSchema> {
    let mut found = FileWords::default();
    for text in texts {
        add_words(text.as_bytes(), &mut found)?;
        if found.references {
            return Err(WholeSchema::Expression);
        }
    }
    let mut hits = Hits::default();
    for word in &found.words {
        resolve(names, word, &mut hits);
    }
    Ok(hits)
}

/// A word that the preprocessor joins holds `part`, and so does the table or
/// sequence name that the word is, or that it abbreviates.
fn resolve_part(names: &SchemaNames, part: &str, used: &mut Hits) {
    for (database, schema) in names.databases.iter().enumerate() {
        for table in schema.tables_holding(part) {
            used.tables.insert((database, table));
        }
        for sequence in schema.sequences.iter().filter(|name| name.contains(part)) {
            used.sequences.insert((database, sequence.clone()));
        }
    }
}

fn resolve(names: &SchemaNames, word: &str, used: &mut Hits) {
    for (database, schema) in names.databases.iter().enumerate() {
        for (namespace, matches) in [
            (Namespace::Table, schema.tables_of(word)),
            (Namespace::Field, schema.field_tables_of(word)),
        ] {
            match matches {
                Matches::None => {}
                Matches::One(table) => {
                    used.tables.insert((database, table));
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
fn add_words(text: &[u8], found: &mut FileWords) -> Result<(), WholeSchema> {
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
    if references::names_a_built_in(&plain) {
        return Err(WholeSchema::BuiltIn);
    }
    found.references |= plain.contains(&b'{');
    scan(text, found)?;
    if let Cow::Owned(plain) = &plain {
        scan(plain, found)?;
    }
    if !plain.iter().copied().any(escapes::is_escape) {
        return Ok(());
    }
    scan(&escapes::joined(&plain), found)?;
    scan(&escapes::joined(&escapes::spaced(&plain)), found)
}

fn add_value_ends(text: &[u8], found: &mut FileWords) {
    for name in escapes::value_ends(text) {
        let ends = found.value_ends.get_or_insert_default();
        match name {
            Some([]) => {}
            Some(name) => {
                let name = name.iter().map(|byte| byte.to_ascii_lowercase());
                ends.names.insert(name.map(char::from).collect());
            }
            None => ends.from_a_reference = true,
        }
    }
}

fn scan(text: &[u8], found: &mut FileWords) -> Result<(), WholeSchema> {
    let mut start = 0;
    let mut lower = String::new();
    for end in 0..=text.len() {
        if end < text.len() && is_name_byte(text[end]) {
            continue;
        }
        let run = &text[start..end];
        let (from, before) = (start, start.checked_sub(1).map(|at| text[at]));
        let after = text.get(end).copied();
        start = end + 1;
        // `{&a}{&b}` joins two values with no text of its own.
        if run.is_empty() {
            if before == Some(b'}') && after == Some(b'{') {
                return Err(WholeSchema::JoinedName);
            }
            continue;
        }
        if references::is_behind_an_escape(text, from, end) {
            return Err(WholeSchema::JoinedName);
        }
        lower.clear();
        lower.extend(
            run.iter()
                .map(|&byte| char::from(byte.to_ascii_lowercase())),
        );
        if (before == Some(b'}') || after == Some(b'{')) && !found.parts.contains(&lower) {
            found.parts.insert(lower.clone());
        }
        // A name starts with a letter; `-customer.number` negates a field.
        let word = lower.trim_start_matches(|c: char| !c.is_ascii_alphabetic());
        if !word.is_empty() && !found.words.contains(word) {
            found.words.insert(word.to_string());
        }
    }
    Ok(())
}
