//! The fields and indexes a temp-table has, with what its `LIKE` clause
//! inherits.
//!
//! This is the one definition of those rules; the hover and the effects
//! analysis both read it. The rules are the ones OpenEdge 12.8.9 applies:
//!
//! - `LIKE src` takes all fields and indexes of `src` when the statement has
//!   no `USE-INDEX` and no own `INDEX`.
//! - `USE-INDEX` takes only the named indexes, in the order of `src`. The one
//!   marked `AS PRIMARY` is primary. With none marked, the primary index of
//!   `src` stays primary when it is taken. An own `INDEX` is added to them.
//! - An own `INDEX` without `USE-INDEX` inherits no index: the temp-table has
//!   only its own indexes. An own `IS PRIMARY` index replaces the inherited
//!   primary index.
//! - A table has one primary index. When none is marked, the first is.

use oxabl_ast::{NamePool, SortDirection, TempTableIndex, UseIndex};

use crate::schema::{Index, Table};

/// One index of a temp-table or a database table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EffectiveIndex {
    pub name: String,
    pub primary: bool,
    pub unique: bool,
    pub word: bool,
    pub inactive: bool,
    /// The names of the fields, as written.
    pub fields: Vec<String>,
    /// Whether each field sorts descending, in the order of `fields`. A
    /// temp-table field with no direction of its own takes the direction of
    /// the field before it (OpenEdge 12.8.9: `INDEX i a DESCENDING b` sorts
    /// `b` descending too).
    pub descending: Vec<bool>,
}

impl EffectiveIndex {
    pub fn from_schema(index: &Index) -> EffectiveIndex {
        EffectiveIndex {
            name: index.display_name.clone(),
            primary: index.primary,
            unique: index.unique,
            word: index.word,
            inactive: index.inactive,
            fields: index
                .fields
                .iter()
                .map(|part| part.display_name.clone())
                .collect(),
            descending: index.fields.iter().map(|part| !part.ascending).collect(),
        }
    }

    pub fn from_temp_table(index: &TempTableIndex, names: &NamePool) -> EffectiveIndex {
        let mut descending = false;
        EffectiveIndex {
            name: names.get(index.name.name).to_owned(),
            primary: index.is_primary,
            unique: index.is_unique,
            word: index.is_word_index,
            inactive: false,
            fields: index
                .fields
                .iter()
                .map(|field| names.get(field.name.name).to_owned())
                .collect(),
            descending: index
                .fields
                .iter()
                .map(|field| {
                    if let Some(direction) = field.direction {
                        descending = direction == SortDirection::Descending;
                    }
                    descending
                })
                .collect(),
        }
    }
}

/// The effective fields and indexes of a table.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct EffectiveTable {
    /// The names of the fields, as written.
    pub fields: Vec<String>,
    pub indexes: Vec<EffectiveIndex>,
}

impl EffectiveTable {
    /// A database table, the source of a `LIKE`.
    pub fn from_schema(table: &Table) -> EffectiveTable {
        EffectiveTable {
            fields: table
                .fields
                .iter()
                .map(|field| field.display_name.clone())
                .collect(),
            indexes: table
                .indexes
                .iter()
                .map(EffectiveIndex::from_schema)
                .collect(),
        }
    }

    /// The temp-table that a `DEFINE TEMP-TABLE` declares. `source` is the
    /// effective table of its `LIKE` clause, and `None` when the statement has
    /// none. The caller decides what an unknown source means: it must not pass
    /// an empty table for one.
    pub fn declare<'a>(
        source: Option<EffectiveTable>,
        use_indexes: &[UseIndex],
        fields: impl IntoIterator<Item = &'a str>,
        indexes: &[TempTableIndex],
        names: &NamePool,
    ) -> EffectiveTable {
        let (mut all_fields, mut inherited) = match source {
            Some(source) => {
                let inherited = if !use_indexes.is_empty() {
                    used_indexes(source.indexes, use_indexes, names)
                } else if indexes.is_empty() {
                    source.indexes
                } else {
                    // An own `INDEX` without `USE-INDEX` inherits no index:
                    // OpenEdge 12.8.9 gives the temp-table only its own.
                    Vec::new()
                };
                (source.fields, inherited)
            }
            None => (Vec::new(), Vec::new()),
        };
        all_fields.extend(fields.into_iter().map(str::to_string));
        let own = indexes
            .iter()
            .map(|index| EffectiveIndex::from_temp_table(index, names));
        let own_primary = indexes.iter().any(|index| index.is_primary);
        if own_primary {
            for index in &mut inherited {
                index.primary = false;
            }
        }
        inherited.extend(own);
        if !inherited.iter().any(|index| index.primary)
            && let Some(first) = inherited.first_mut()
        {
            first.primary = true;
        }
        EffectiveTable {
            fields: all_fields,
            indexes: inherited,
        }
    }
}

/// The inherited indexes that `USE-INDEX` names, in the order of the source
/// table.
fn used_indexes(
    inherited: Vec<EffectiveIndex>,
    used: &[UseIndex],
    names: &NamePool,
) -> Vec<EffectiveIndex> {
    let named = |index: &EffectiveIndex, only_primary: bool| {
        used.iter().any(|wanted| {
            index.name.eq_ignore_ascii_case(names.get(wanted.name.name))
                && (!only_primary || wanted.as_primary)
        })
    };
    let chosen = inherited.iter().position(|index| named(index, true));
    inherited
        .into_iter()
        .enumerate()
        .filter(|(_, index)| named(index, false))
        .map(|(at, mut index)| {
            if chosen.is_some() {
                index.primary = Some(at) == chosen;
            }
            index
        })
        .collect()
}

/// The fields an `OF` join matches by equality, as the compiler picks them: the
/// components of the one unique index of `other` that `own` has all of, else
/// of the one unique index of `own` that `other` has all of. The names are
/// the spelling of the table that owns the index.
///
/// `None` when no such index exists, and when a side has more than one: the
/// compiler refuses the join with error 446 ("More than one index found").
/// It is `None` too where OpenEdge was not asked: a covering unique index on
/// each side, and a covering unique index that is inactive.
pub fn of_join_fields(own: &EffectiveTable, other: &EffectiveTable) -> Option<Vec<String>> {
    match (covering_index(other, own), covering_index(own, other)) {
        (Cover::One(index), Cover::None) | (Cover::None, Cover::One(index)) => {
            Some(index.fields.clone())
        }
        _ => None,
    }
}

enum Cover<'a> {
    None,
    One(&'a EffectiveIndex),
    /// More than one, or one that is not known to count.
    Many,
}

/// The unique indexes of `owner` whose fields `by` all has.
fn covering_index<'a>(owner: &'a EffectiveTable, by: &EffectiveTable) -> Cover<'a> {
    let covered = |index: &&EffectiveIndex| {
        index.unique
            && !index.fields.is_empty()
            && index
                .fields
                .iter()
                .all(|c| by.fields.iter().any(|f| f.eq_ignore_ascii_case(c)))
    };
    let mut found = owner.indexes.iter().filter(covered);
    match (found.next(), found.next()) {
        // The compiler may skip an inactive index or refuse the join: not
        // decided.
        (Some(index), None) if index.inactive => Cover::Many,
        (Some(index), None) => Cover::One(index),
        (Some(_), Some(_)) => Cover::Many,
        (None, _) => Cover::None,
    }
}
