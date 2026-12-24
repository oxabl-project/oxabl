//! The part of the database schema that a compile of a unit can read.
//!
//! The answer comes from the words of the source files and not from what oxabl
//! resolved, so a construct that oxabl does not understand cannot hide a table.
//! A word names a table, a field or a sequence by the rules that OpenEdge
//! 12.8.9 showed; `docs/design/build-tool/compile-key.md`, "The schema that a
//! unit uses", lists them. No compile key reads this yet.

mod comments;
mod escapes;
mod references;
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

    /// The tables whose name or a field name holds `part`.
    fn tables_holding<'a>(&'a self, part: &'a str) -> impl Iterator<Item = usize> + 'a {
        let by_name = self
            .tables
            .iter()
            .enumerate()
            .filter(move |(_, (name, _))| name.contains(part))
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
/// and every include and class of its closure that [`sources`] lists, so that
/// each branch of an `&IF` counts. A comment counts only when a compile may
/// read it.
pub fn schema_use<'a>(
    names: &SchemaNames,
    texts: impl IntoIterator<Item = &'a [u8]>,
) -> Result<SchemaUse, WholeSchema> {
    let mut found = Found::default();
    for text in texts {
        add_words(&without_comments(text), &mut found)?;
        // A comment in a value takes no place in it: the text as it is.
        add_value_ends(&escapes::without_digraphs(text), &mut found);
    }
    let Found {
        mut words,
        mut parts,
        value_ends,
        references,
    } = found;
    // The value of one file can stand in another one.
    if let Some(ends) = value_ends.filter(|_| references) {
        // A value that is only an escape makes a letter of the digits after it.
        let octal = |part: &String| part.starts_with(|c| matches!(c, '0'..='7'));
        if ends.from_a_reference || parts.iter().any(octal) {
            return Err(WholeSchema::JoinedName);
        }
        parts.extend(ends.names);
    }
    let mut used = SchemaUse::default();
    for part in &parts {
        resolve_part(names, part, &mut used);
    }
    used.parts = parts;
    // The expressions of each new table bring words, which can bring tables.
    let mut read = BTreeSet::new();
    let mut fresh = words.clone();
    loop {
        for word in &fresh {
            resolve(names, word, &mut used);
        }
        let mut brought = Found::default();
        for (database, table) in &used.tables {
            if !read.insert((*database, table.clone())) {
                continue;
            }
            let tables = &names.databases[*database].tables;
            let index = tables.partition_point(|(name, _)| name < table);
            assert_eq!(&tables[index].0, table, "a used table is in the schema");
            for expression in &tables[index].1 {
                add_words(expression.as_bytes(), &mut brought)?;
                if brought.references {
                    return Err(WholeSchema::Expression);
                }
            }
        }
        fresh = brought.words.difference(&words).cloned().collect();
        if fresh.is_empty() {
            return Ok(used);
        }
        words.extend(fresh.iter().cloned());
    }
}

/// A word that the preprocessor joins holds `part`, and so does the table or
/// sequence name that the word is, or that it abbreviates.
fn resolve_part(names: &SchemaNames, part: &str, used: &mut SchemaUse) {
    for (database, schema) in names.databases.iter().enumerate() {
        for table in schema.tables_holding(part) {
            used.tables
                .insert((database, schema.tables[table].0.clone()));
        }
        for sequence in schema.sequences.iter().filter(|name| name.contains(part)) {
            used.sequences.insert((database, sequence.clone()));
        }
    }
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

/// What the files show before a schema resolves it.
#[derive(Default)]
struct Found {
    words: BTreeSet<String>,
    parts: BTreeSet<String>,
    /// Set when a value can end in an escape, which then joins or changes what
    /// follows its reference.
    value_ends: Option<ValueEnds>,
    /// A file has a reference.
    references: bool,
}

#[derive(Default)]
struct ValueEnds {
    /// The names that stand right before such an escape.
    names: BTreeSet<String>,
    from_a_reference: bool,
}

/// Adds the words of `text`, and those that the compiler reads from its
/// digraphs and escapes (`~`, and `\` on UNIX). An escape inside a name, also
/// before a line break, joins the parts; `~t`, `~n` and `~r` are white space.
fn add_words(text: &[u8], found: &mut Found) -> Result<(), WholeSchema> {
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

fn add_value_ends(text: &[u8], found: &mut Found) {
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

fn scan(text: &[u8], found: &mut Found) -> Result<(), WholeSchema> {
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
