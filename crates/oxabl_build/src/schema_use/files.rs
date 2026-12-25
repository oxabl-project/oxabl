//! The two steps of the answer. The words of a file do not depend on a schema,
//! so a store can keep them. A file is resolved against the names once, and
//! the answer of a unit joins the results of its files: a closure has hundreds
//! of files and a build has thousands of units.

use std::collections::BTreeSet;

use super::comments::without_comments;
use super::{Name, Namespace, SchemaNames, SchemaUse, WholeSchema, add_value_ends, add_words};
use super::{escapes, resolve, resolve_part};

/// What one file shows, with no schema.
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct FileWords {
    /// The names the file holds, in lower case.
    pub words: BTreeSet<String>,
    /// The parts of names that touch a reference.
    pub parts: BTreeSet<String>,
    /// Set when a value can end in an escape, which then joins or changes what
    /// follows its reference.
    pub value_ends: Option<ValueEnds>,
    /// The file has a reference.
    pub references: bool,
}

#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct ValueEnds {
    /// The names that stand right before such an escape.
    pub names: BTreeSet<String>,
    pub from_a_reference: bool,
}

/// The words of `text`: a file as it is on disk, or a class signature.
pub fn file_words(text: &[u8]) -> Result<FileWords, WholeSchema> {
    let mut found = FileWords::default();
    add_words(&without_comments(text), &mut found)?;
    // A comment in a value takes no place in it: the text as it is.
    add_value_ends(&escapes::without_digraphs(text), &mut found);
    Ok(found)
}

/// A table by its database and its place in the sorted tables of it.
pub(super) type TableId = (usize, usize);

/// What some words name.
#[derive(Debug, Default, Clone)]
pub(super) struct Hits {
    pub tables: BTreeSet<TableId>,
    pub sequences: BTreeSet<Name>,
    pub ambiguous: BTreeSet<(usize, Namespace, String)>,
}

impl Hits {
    fn add(&mut self, other: &Hits) {
        self.tables.extend(&other.tables);
        self.sequences.extend(other.sequences.iter().cloned());
        self.ambiguous.extend(other.ambiguous.iter().cloned());
    }
}

/// One file resolved against the names of the databases.
#[derive(Debug, Clone)]
pub struct FileUse {
    /// The words and the parts.
    direct: Hits,
    parts: BTreeSet<String>,
    /// The names before a value end, which count only when the unit has a
    /// reference.
    ends: Option<(Hits, ValueEnds)>,
    references: bool,
}

impl SchemaNames {
    pub fn file_use(&self, file: &FileWords) -> FileUse {
        let mut direct = Hits::default();
        for word in &file.words {
            resolve(self, word, &mut direct);
        }
        for part in &file.parts {
            resolve_part(self, part, &mut direct);
        }
        let ends = file.value_ends.as_ref().map(|ends| {
            let mut hits = Hits::default();
            for name in &ends.names {
                resolve_part(self, name, &mut hits);
            }
            (hits, ends.clone())
        });
        FileUse {
            direct,
            parts: file.parts.clone(),
            ends,
            references: file.references,
        }
    }

    /// The answer for a unit that reads `files`.
    pub fn unit_use<'a>(
        &self,
        files: impl IntoIterator<Item = &'a FileUse>,
    ) -> Result<SchemaUse, WholeSchema> {
        let mut all = Hits::default();
        let mut parts = BTreeSet::new();
        let mut ends = Vec::new();
        let mut references = false;
        for file in files {
            all.add(&file.direct);
            parts.extend(file.parts.iter().cloned());
            ends.extend(file.ends.as_ref());
            references |= file.references;
        }
        // The value of one file can stand in another one.
        if references && !ends.is_empty() {
            // A value that is only an escape makes a letter of the digits after it.
            let octal = |part: &String| part.starts_with(|c| matches!(c, '0'..='7'));
            if ends.iter().any(|(_, end)| end.from_a_reference) || parts.iter().any(octal) {
                return Err(WholeSchema::JoinedName);
            }
            for (hits, end) in ends {
                all.add(hits);
                parts.extend(end.names.iter().cloned());
            }
        }
        // The expressions of each new table bring words, which can bring tables.
        let mut pending: Vec<TableId> = all.tables.iter().copied().collect();
        while let Some((database, table)) = pending.pop() {
            let brought = self.databases[database].expressions[table]
                .as_ref()
                .map_err(|&why| why)?;
            for &id in &brought.tables {
                if all.tables.insert(id) {
                    pending.push(id);
                }
            }
            all.sequences.extend(brought.sequences.iter().cloned());
            all.ambiguous.extend(brought.ambiguous.iter().cloned());
        }
        Ok(SchemaUse {
            tables: all
                .tables
                .into_iter()
                .map(|(database, table)| (database, self.databases[database].tables[table].clone()))
                .collect(),
            sequences: all.sequences,
            ambiguous: all.ambiguous,
            parts,
        })
    }
}
