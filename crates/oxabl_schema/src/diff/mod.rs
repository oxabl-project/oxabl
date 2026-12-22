//! The structural difference of two schemas.
//!
//! [`diff`] pairs the tables, fields, indexes and sequences of two schemas by
//! name, ignoring case, and lists what was added, removed and changed, and
//! which attributes changed. Two objects of different names are one renamed
//! object only when a hint says so (`hints`): the diff never guesses a rename.
//! The attributes it compares are the table of `attributes`, which the writer
//! of a delta reads too, so the two cannot disagree on what a change is.
//!
//! An object appears in the result only when it differs. A table whose own
//! attributes are the same but whose fields or indexes differ is a table with
//! the change `Same`. An added or removed table carries no field or index of
//! its own: the table is the change. Every list is in the order of the folded
//! name, which makes the result the same for the same two schemas.
//!
//! The cost is linear in the objects and the attributes: one map from folded
//! name to object for each side.

mod databases;
pub use databases::{
    DatabaseDiff, database_hint_problems, diff_databases, diff_databases_with_hints,
};
mod attributes;
mod delta;
mod hints;
mod render;

use rustc_hash::FxHashMap;

use crate::schema::{Field, Index, Schema, Sequence, Table};

pub use attributes::{AttrChange, AttrClass};
pub use delta::{Delta, DeltaError, DeltaOptions, write_delta, write_delta_with};
pub use hints::{MAX_HINT_LINES, NameHint, RenameHints, read_rename_hints};

use attributes::{FIELD_ROWS, INDEX_ROWS, Row, SEQUENCE_ROWS, TABLE_ROWS, changes, field_extras};
use hints::{Resolved, Scope, resolve};

/// What happened to one object.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ObjectChange {
    Added,
    Removed,
    /// The object has the name of its `from` in the first schema, and a hint
    /// says that it was renamed.
    Renamed {
        from: String,
    },
    /// The attributes of the object differ.
    Changed,
    /// The object is as it was; only what it holds differs.
    Same,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TableDiff {
    /// The name in the second schema; of a removed table, in the first.
    pub name: String,
    pub change: ObjectChange,
    pub attributes: Vec<AttrChange>,
    pub fields: Vec<FieldDiff>,
    pub indexes: Vec<IndexDiff>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FieldDiff {
    pub name: String,
    pub change: ObjectChange,
    pub attributes: Vec<AttrChange>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexDiff {
    pub name: String,
    pub change: ObjectChange,
    pub attributes: Vec<AttrChange>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SequenceDiff {
    pub name: String,
    pub change: ObjectChange,
    pub attributes: Vec<AttrChange>,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct SchemaDiff {
    pub tables: Vec<TableDiff>,
    pub sequences: Vec<SequenceDiff>,
    /// The hints that were not applied, each with its line.
    pub hint_problems: Vec<String>,
}

impl SchemaDiff {
    /// Whether the two schemas are the same. A problem of a hint is not a
    /// difference of the schemas.
    pub fn is_empty(&self) -> bool {
        self.tables.is_empty() && self.sequences.is_empty()
    }

    /// The same diff without the physical attributes (areas, buffer pools,
    /// LOB storage). An object whose only changes were physical is gone.
    #[must_use]
    pub fn logical_only(&self) -> SchemaDiff {
        let mut out = self.clone();
        for table in &mut out.tables {
            keep_logical(&mut table.attributes, &mut table.change);
            for field in &mut table.fields {
                keep_logical(&mut field.attributes, &mut field.change);
            }
            table.fields.retain(|f| f.change != ObjectChange::Same);
            for index in &mut table.indexes {
                keep_logical(&mut index.attributes, &mut index.change);
            }
            table.indexes.retain(|i| i.change != ObjectChange::Same);
        }
        out.tables.retain(|t| {
            t.change != ObjectChange::Same || !t.fields.is_empty() || !t.indexes.is_empty()
        });
        for sequence in &mut out.sequences {
            keep_logical(&mut sequence.attributes, &mut sequence.change);
        }
        out.sequences.retain(|s| s.change != ObjectChange::Same);
        out
    }
}

/// Drop the physical changes; an object left with none is the same object.
fn keep_logical(attributes: &mut Vec<AttrChange>, change: &mut ObjectChange) {
    attributes.retain(|a| a.class == AttrClass::Logical);
    if attributes.is_empty() && *change == ObjectChange::Changed {
        *change = ObjectChange::Same;
    }
}

/// An object that a schema keeps by name.
trait Named {
    /// The case-folded name.
    fn key(&self) -> &str;
    fn display(&self) -> &str;
}

macro_rules! named {
    ($($ty:ty),*) => {$(
        impl Named for $ty {
            fn key(&self) -> &str {
                self.name.as_ref()
            }
            fn display(&self) -> &str {
                &self.display_name
            }
        }
    )*};
}
named!(Table, Field, Index, Sequence);

/// Two objects that are one, or one that has no partner.
enum Pair<'a, T> {
    Both { a: &'a T, b: &'a T, renamed: bool },
    OnlyA(&'a T),
    OnlyB(&'a T),
}

impl<T: Named> Pair<'_, T> {
    /// The name that the entry is listed under: the one of the second side.
    fn sort_key(&self) -> &str {
        match self {
            Pair::Both { b, .. } | Pair::OnlyB(b) => b.key(),
            Pair::OnlyA(a) => a.key(),
        }
    }
}

/// Pair two lists of objects: first by the accepted renames (folded names),
/// then by equal name. The result is in the order of the folded name.
fn pair<'a, T: Named>(a: &[&'a T], b: &[&'a T], renames: &[(String, String)]) -> Vec<Pair<'a, T>> {
    let at_a: FxHashMap<&str, usize> = a.iter().enumerate().map(|(i, o)| (o.key(), i)).collect();
    let at_b: FxHashMap<&str, usize> = b.iter().enumerate().map(|(i, o)| (o.key(), i)).collect();
    let mut taken_a = vec![false; a.len()];
    let mut taken_b = vec![false; b.len()];
    let mut out = Vec::with_capacity(a.len().max(b.len()));
    for (old, new) in renames {
        if let (Some(&i), Some(&j)) = (at_a.get(old.as_str()), at_b.get(new.as_str())) {
            taken_a[i] = true;
            taken_b[j] = true;
            out.push(Pair::Both {
                a: a[i],
                b: b[j],
                renamed: true,
            });
        }
    }
    for (i, object) in a.iter().enumerate() {
        if taken_a[i] {
            continue;
        }
        match at_b.get(object.key()) {
            Some(&j) if !taken_b[j] => {
                taken_b[j] = true;
                out.push(Pair::Both {
                    a: object,
                    b: b[j],
                    renamed: false,
                });
            }
            _ => out.push(Pair::OnlyA(object)),
        }
    }
    for (j, object) in b.iter().enumerate() {
        if !taken_b[j] {
            out.push(Pair::OnlyB(object));
        }
    }
    out.sort_by(|x, y| x.sort_key().cmp(y.sort_key()));
    out
}

/// What a pair of objects comes to, with the attributes that differ. `None`
/// for a pair that is the same.
fn compare<T: Named>(
    pair: &Pair<'_, T>,
    rows: &[Row<T>],
    extra: impl FnOnce(&T, &T) -> Vec<AttrChange>,
) -> Option<(String, ObjectChange, Vec<AttrChange>)> {
    match pair {
        Pair::OnlyA(a) => Some((a.display().to_string(), ObjectChange::Removed, Vec::new())),
        Pair::OnlyB(b) => Some((b.display().to_string(), ObjectChange::Added, Vec::new())),
        Pair::Both { a, b, renamed } => {
            let mut attributes = changes(rows, a, b, *renamed);
            attributes.extend(extra(a, b));
            let change = if *renamed {
                ObjectChange::Renamed {
                    from: a.display().to_string(),
                }
            } else if attributes.is_empty() {
                return None;
            } else {
                ObjectChange::Changed
            };
            Some((b.display().to_string(), change, attributes))
        }
    }
}

/// The differences of the schema `a` to the schema `b`.
///
/// `hints` pairs objects whose names differ; a hint that cannot be applied is
/// listed in [`SchemaDiff::hint_problems`] and changes nothing.
pub fn diff(a: &Schema, b: &Schema, hints: &RenameHints) -> SchemaDiff {
    let tables_a: Vec<&Table> = a.tables().map(|(_, t)| t).collect();
    let tables_b: Vec<&Table> = b.tables().map(|(_, t)| t).collect();
    let sequences_a: Vec<&Sequence> = a.sequences().collect();
    let sequences_b: Vec<&Sequence> = b.sequences().collect();
    let resolved = resolve(
        hints,
        &Scope::new(&tables_a, &sequences_a),
        &Scope::new(&tables_b, &sequences_b),
    );
    let tables = pair(&tables_a, &tables_b, &resolved.tables)
        .iter()
        .filter_map(|p| table_diff(p, &resolved))
        .collect();
    let sequences = pair(&sequences_a, &sequences_b, &resolved.sequences)
        .iter()
        .filter_map(|p| {
            let (name, change, attributes) = compare(p, SEQUENCE_ROWS, |_, _| Vec::new())?;
            Some(SequenceDiff {
                name,
                change,
                attributes,
            })
        })
        .collect();
    SchemaDiff {
        tables,
        sequences,
        hint_problems: resolved.problems,
    }
}

fn table_diff(pair: &Pair<'_, Table>, resolved: &Resolved) -> Option<TableDiff> {
    let own = compare(pair, TABLE_ROWS, |_, _| Vec::new());
    let (fields, indexes) = match pair {
        Pair::Both { a, b, .. } => (field_diffs(a, b, resolved), index_diffs(a, b, resolved)),
        Pair::OnlyA(_) | Pair::OnlyB(_) => (Vec::new(), Vec::new()),
    };
    if let Some((name, change, attributes)) = own {
        return Some(TableDiff {
            name,
            change,
            attributes,
            fields,
            indexes,
        });
    }
    // `compare` gives nothing only for a pair of one table with no change of
    // its own: it is listed only for what it holds.
    let Pair::Both { b, .. } = pair else {
        return None;
    };
    if fields.is_empty() && indexes.is_empty() {
        return None;
    }
    Some(TableDiff {
        name: b.display_name.clone(),
        change: ObjectChange::Same,
        attributes: Vec::new(),
        fields,
        indexes,
    })
}

fn field_diffs(a: &Table, b: &Table, resolved: &Resolved) -> Vec<FieldDiff> {
    let renames = resolved
        .fields
        .get(a.name.as_str())
        .map_or(&[][..], Vec::as_slice);
    let (fa, fb): (Vec<&Field>, Vec<&Field>) =
        (a.fields.iter().collect(), b.fields.iter().collect());
    pair(&fa, &fb, renames)
        .iter()
        .filter_map(|p| {
            let (name, change, attributes) = compare(p, FIELD_ROWS, field_extras)?;
            Some(FieldDiff {
                name,
                change,
                attributes,
            })
        })
        .collect()
}

/// The indexes of `a` with each field that a rename hint renames given the
/// name that `b` has for it: a `RENAME FIELD` renames the field in every index
/// that uses it (step RN03), so such an index has not changed.
fn indexes_after_field_renames(
    a: &Table,
    b: &Table,
    field_renames: &[(String, String)],
) -> Vec<Index> {
    let mut indexes = a.indexes.clone();
    if field_renames.is_empty() {
        return indexes;
    }
    for part in indexes.iter_mut().flat_map(|index| index.fields.iter_mut()) {
        let renamed = field_renames
            .iter()
            .find(|(old, _)| old.as_str() == part.name.as_str());
        if let Some((_, new)) = renamed
            && let Some(field) = b.fields.iter().find(|f| f.name.as_str() == new.as_str())
        {
            part.name = field.name.clone();
            part.display_name.clone_from(&field.display_name);
        }
    }
    indexes
}

fn index_diffs(a: &Table, b: &Table, resolved: &Resolved) -> Vec<IndexDiff> {
    let renames = resolved
        .indexes
        .get(a.name.as_str())
        .map_or(&[][..], Vec::as_slice);
    let field_renames = resolved
        .fields
        .get(a.name.as_str())
        .map_or(&[][..], Vec::as_slice);
    let renamed_indexes = indexes_after_field_renames(a, b, field_renames);
    let (ia, ib): (Vec<&Index>, Vec<&Index>) =
        (renamed_indexes.iter().collect(), b.indexes.iter().collect());
    pair(&ia, &ib, renames)
        .iter()
        .filter_map(|p| {
            let (name, change, attributes) = compare(p, INDEX_ROWS, |_, _| Vec::new())?;
            Some(IndexDiff {
                name,
                change,
                attributes,
            })
        })
        .collect()
}
