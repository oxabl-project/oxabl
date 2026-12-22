//! The files that a schema change can affect, from the dependency graph.
//!
//! [`changed_names`] reads a [`SchemaDiff`] and lists the names of the current
//! schema that the change touches. [`affected`] turns those names into the root
//! files to analyse again: the files that depend on a changed table or sequence,
//! directly or through other files, and the roots that a new name can make
//! ambiguous. A file that the pass could
//! not read in full is listed apart, and is never counted as safe.
//!
//! With two or more databases each name is `database.name`
//! ([`changed_names_of_databases`]), and a new or removed name reaches the files
//! that looked it up (`docs/design/multi-database.md`, "Lookup keys"), so no
//! upper bound is needed.
//!
//! What counts as a change of a table: any difference inside it. A new field
//! can add a finding to a file that never names it (a `CREATE` that now misses
//! a mandatory field), so every dependent of a table with a new, removed or
//! changed field or index is analysed. A new table or sequence can only remove
//! findings (a name that was unknown now is known), except that its name can
//! turn an abbreviated use into an ambiguous one: those uses are the
//! `conflicts` of the usage index, or, with no index, an upper bound.

use std::collections::{BTreeMap, BTreeSet};
use std::path::PathBuf;

use oxabl_schema::{DatabaseDiff, FieldDiff, ObjectChange, SchemaDiff, TableDiff};

use crate::ReverseGraph;
use crate::reverse::Subject;
use crate::usage::{Conflict, NewName};

/// The names a schema change touches, in the folded spelling of the current
/// schema.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ChangedNames {
    /// Tables that a file can depend on and that differ: changed, removed,
    /// renamed (under the old name) or holding a different field or index.
    pub tables: BTreeSet<String>,
    /// Sequences that are changed, removed or renamed (under the old name).
    pub sequences: BTreeSet<String>,
    /// Tables of the proposed schema that the current one lacks, as written.
    pub new_tables: Vec<String>,
    /// Fields of the proposed schema that the current one lacks, as written,
    /// with the name of their table.
    pub new_fields: Vec<(String, String)>,
    /// Fields of the current schema whose data type changes, as the current
    /// schema spells their table and name. A program that reads one is not known
    /// to compile: the type check does not see every expression.
    pub retyped_fields: Vec<(String, String)>,
    /// Sequences of the proposed schema that the current one lacks. Only
    /// [`changed_names_of_databases`] fills it: with one database a new
    /// sequence changes nothing that compiles today.
    pub new_sequences: Vec<String>,
}

/// Why a program that reads a field of a changed data type is not known to be
/// unaffected.
pub const RETYPED_REASON: &str = "the data type changes; oxabl does not type every expression";

impl ChangedNames {
    /// Whether the change touches no name.
    pub fn is_empty(&self) -> bool {
        self.tables.is_empty()
            && self.sequences.is_empty()
            && self.new_tables.is_empty()
            && self.new_fields.is_empty()
            && self.retyped_fields.is_empty()
            && self.new_sequences.is_empty()
    }

    /// The new names, for the abbreviation check of the usage index.
    pub fn new_names(&self) -> Vec<NewName> {
        let tables = self.new_tables.iter().map(|table| NewName {
            table: table.clone(),
            field: None,
            sequence: false,
        });
        let sequences = self.new_sequences.iter().map(|sequence| NewName {
            table: sequence.clone(),
            field: None,
            sequence: true,
        });
        let fields = self.new_fields.iter().map(|(table, field)| NewName {
            table: table.clone(),
            field: Some(field.clone()),
            sequence: false,
        });
        tables.chain(sequences).chain(fields).collect()
    }
}

fn fold(name: &str) -> String {
    name.to_ascii_lowercase()
}

/// The field, as the current schema names it and its table, when the change
/// gives it another data type.
fn retyped(table: &TableDiff, field: &FieldDiff) -> Option<(String, String)> {
    let kept = !matches!(field.change, ObjectChange::Added | ObjectChange::Removed);
    let retyped = field
        .attributes
        .iter()
        .any(|attribute| attribute.keyword == "AS");
    if !(kept && retyped) {
        return None;
    }
    let old = |change: &ObjectChange, name: &String| match change {
        ObjectChange::Renamed { from } => from.clone(),
        _ => name.clone(),
    };
    Some((
        old(&table.change, &table.name),
        old(&field.change, &field.name),
    ))
}

/// The names that `diff` (current to proposed) touches.
pub fn changed_names(diff: &SchemaDiff) -> ChangedNames {
    let mut names = ChangedNames::default();
    for table in &diff.tables {
        match &table.change {
            ObjectChange::Added => names.new_tables.push(table.name.clone()),
            ObjectChange::Removed => {
                names.tables.insert(fold(&table.name));
            }
            ObjectChange::Renamed { from } => {
                names.tables.insert(fold(from));
                names.new_tables.push(table.name.clone());
            }
            ObjectChange::Changed => {
                names.tables.insert(fold(&table.name));
            }
            ObjectChange::Same => {}
        }
        // A renamed table is read under its old name until the code changes.
        let held = match &table.change {
            ObjectChange::Renamed { from } => fold(from),
            _ => fold(&table.name),
        };
        let inside = !table.fields.is_empty() || !table.indexes.is_empty();
        if inside && !matches!(table.change, ObjectChange::Added | ObjectChange::Removed) {
            names.tables.insert(held);
        }
        for field in &table.fields {
            names.retyped_fields.extend(retyped(table, field));
            let renamed_or_added = matches!(
                field.change,
                ObjectChange::Added | ObjectChange::Renamed { .. }
            );
            if renamed_or_added && !matches!(table.change, ObjectChange::Added) {
                names
                    .new_fields
                    .push((table.name.clone(), field.name.clone()));
            }
        }
    }
    for sequence in &diff.sequences {
        match &sequence.change {
            ObjectChange::Removed | ObjectChange::Changed => {
                names.sequences.insert(fold(&sequence.name));
            }
            ObjectChange::Renamed { from } => {
                names.sequences.insert(fold(from));
            }
            ObjectChange::Added | ObjectChange::Same => {}
        }
    }
    names
}

/// [`changed_names`] of each database of two layouts, with every table and
/// sequence named `database.name`, folded, as the edges of a schema of two or
/// more databases name them.
pub fn changed_names_of_databases(databases: &[DatabaseDiff]) -> ChangedNames {
    let mut names = ChangedNames::default();
    for database in databases {
        let key = |name: &str| format!("{}.{}", fold(&database.name), fold(name));
        let one = changed_names(&database.diff);
        names.tables.extend(one.tables.iter().map(|name| key(name)));
        names
            .sequences
            .extend(one.sequences.iter().map(|name| key(name)));
        names
            .new_tables
            .extend(one.new_tables.iter().map(|name| key(name)));
        let fields = one.new_fields.into_iter();
        names
            .new_fields
            .extend(fields.map(|(table, field)| (key(&table), field)));
        let fields = one.retyped_fields.into_iter();
        names
            .retyped_fields
            .extend(fields.map(|(table, field)| (key(&table), field)));
        let new = database.diff.sequences.iter().filter(|sequence| {
            matches!(
                sequence.change,
                ObjectChange::Added | ObjectChange::Renamed { .. }
            )
        });
        names
            .new_sequences
            .extend(new.map(|sequence| key(&sequence.name)));
    }
    names
}

/// The tables and sequences that the change of each database removes or renames,
/// as `database.name` of the older schema, folded, for
/// [`UsageIndex::change_conflicts`](crate::usage::UsageIndex::change_conflicts).
pub fn removed_names_of_databases<'a>(
    databases: impl IntoIterator<Item = (&'a str, &'a SchemaDiff)>,
) -> Vec<NewName> {
    let mut out = Vec::new();
    for (database, diff) in databases {
        let mut push = |change: &ObjectChange, name: &str, sequence: bool| {
            let old = match change {
                ObjectChange::Removed => name,
                ObjectChange::Renamed { from } => from,
                _ => return,
            };
            out.push(NewName {
                table: format!("{}.{}", fold(database), fold(old)),
                field: None,
                sequence,
            });
        };
        for table in &diff.tables {
            push(&table.change, &table.name, false);
        }
        for sequence in &diff.sequences {
            push(&sequence.change, &sequence.name, true);
        }
    }
    out
}

/// The roots to analyse again, and what the answer cannot say.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Affected {
    /// Root files, in path order, each once.
    pub roots: Vec<PathBuf>,
    /// Files that can hide a use of a changed name: the pass could not analyse
    /// them, or their edges are incomplete (a parse that recovered, an include
    /// that did not resolve), each with the reason. They are never safe.
    pub unanalysed: Vec<(PathBuf, String)>,
    /// How many roots each changed table or sequence has, by folded name, in
    /// the order tables then sequences. A name no file depends on is listed
    /// with 0.
    pub by_name: Vec<(String, u32)>,
}

/// The root files that `changed` can affect: the files that depend on a changed
/// name, directly or through other files (`ReverseGraph::rebuild_set_of`, as
/// `oxabl/impact` takes them).
///
/// `conflicts` are the uses that the new names make ambiguous
/// ([`UsageIndex::abbreviation_conflicts`](crate::usage::UsageIndex::abbreviation_conflicts)).
/// With `None`, every dependent of a table whose folded name shares its first
/// character with a new table name is added: an upper bound, since it takes the
/// tables that the new name could be an abbreviation of or a longer form of.
///
/// With two or more databases the graph has the lookup keys, so the files that
/// looked up a new name are roots, with `conflicts` or without.
pub fn affected(
    graph: &ReverseGraph,
    changed: &ChangedNames,
    conflicts: Option<&[Conflict]>,
) -> Affected {
    let mut subjects: Vec<Subject> = Vec::new();
    let mut by_name: BTreeMap<(u8, String), u32> = BTreeMap::new();
    for table in &changed.tables {
        let found = graph.dependents(&Subject::table(table));
        // A row that named the table and did not resolve is a file too.
        let files: BTreeSet<PathBuf> = found
            .files()
            .into_iter()
            .map(PathBuf::from)
            .chain(found.unresolved().iter().map(|row| row.file.clone()))
            .collect();
        by_name.insert((0, table.clone()), count(files.len()));
        subjects.push(Subject::table(table));
    }
    for sequence in &changed.sequences {
        let found = graph.sequence_dependents(sequence);
        let files: BTreeSet<PathBuf> = found.files().into_iter().map(PathBuf::from).collect();
        by_name.insert((1, sequence.clone()), count(files.len()));
        subjects.push(Subject::sequence(sequence));
    }
    if !changed.sequences.is_empty() {
        // A computed name can read any sequence.
        subjects.push(Subject::any_sequence());
    }
    if graph.is_multi() {
        let tables = changed.new_tables.iter().map(|name| Subject::table(name));
        subjects.extend(tables);
        let sequences = changed.new_sequences.iter();
        subjects.extend(sequences.map(|name| Subject::sequence(name)));
    } else if conflicts.is_none() {
        add_first_character_subjects(graph, changed, &mut subjects);
    }
    let conflicts = conflicts.into_iter().flatten();
    subjects.extend(conflicts.map(|conflict| Subject::File(conflict.root.clone())));
    Affected {
        roots: graph.rebuild_set_of(&subjects),
        unanalysed: unanalysed(graph),
        by_name: by_name
            .into_iter()
            .map(|((_, name), roots)| (name, roots))
            .collect(),
    }
}

fn count(files: usize) -> u32 {
    u32::try_from(files).unwrap_or(u32::MAX)
}

/// Without an index: each table that starts with the first character of a new
/// table name. A new field is covered by its table, which [`changed_names`]
/// already lists.
fn add_first_character_subjects(
    graph: &ReverseGraph,
    changed: &ChangedNames,
    subjects: &mut Vec<Subject>,
) {
    let firsts: BTreeSet<u8> = changed
        .new_tables
        .iter()
        .filter_map(|name| name.bytes().next())
        .map(|byte| byte.to_ascii_lowercase())
        .collect();
    if firsts.is_empty() {
        return;
    }
    subjects.extend(
        graph
            .table_names()
            .filter(|name| {
                name.bytes()
                    .next()
                    .is_some_and(|byte| firsts.contains(&byte))
            })
            .map(Subject::table),
    );
}

/// The files the graph could not read in full.
fn unanalysed(graph: &ReverseGraph) -> Vec<(PathBuf, String)> {
    let mut out: Vec<(PathBuf, String)> = graph
        .unanalysed()
        .iter()
        .map(|file| (file.file.clone(), file.reason.clone()))
        .collect();
    out.extend(
        graph
            .degraded()
            .iter()
            .filter(|file| file.can_hide_uses())
            .map(|file| {
                let reasons: Vec<&str> = file.reasons.iter().map(|r| r.as_str()).collect();
                (
                    file.file.clone(),
                    format!("its edges are incomplete: {}", reasons.join(", ")),
                )
            }),
    );
    out.sort();
    out.dedup();
    out
}
