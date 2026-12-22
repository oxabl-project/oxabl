//! The uses that a change of table and sequence names reaches, with two or
//! more databases: the probe of the lookup keys and the judge of each use.
//!
//! The probe finds each use whose name the change can move. A written name is
//! a key when it equals a changed name or, for a table, is a leading part of
//! it. The judge looks the name of each use up again under the schema after
//! the change, with the binding the use had, and compares the two answers. It
//! holds no table of cases.

use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_schema::{
    Binding, DatabaseScope, KeyScope, Lookup, LookupSpace, Schema, SequenceId, TableId, fold_atom,
};
use oxabl_semantic::{TableResolution, relookup_table};
use rustc_hash::{FxHashMap, FxHashSet};

use super::conflicts::{Conflict, ConflictKind, NewName};
use super::index::{RowRef, at_u32, count_row, rows};
use super::{Answered, LookupRow, SchemaName, UsageIndex};

/// The lookup rows by what their name asked: the space, the databases and the
/// folded name.
pub(super) type LookupKeys = FxHashMap<Asked, Vec<RowRef>>;

/// What one name asked: the space, the databases and the folded name.
type Asked = (LookupSpace, KeyScope, OxablAtom);

/// What a lookup gives under the schema after a change.
enum After {
    One(SchemaName),
    Ambiguous,
    Nothing,
    /// No run says what the name means.
    Unsure,
}

/// A changed name, apart.
struct Changed<'a> {
    space: LookupSpace,
    database: OxablAtom,
    name: &'a str,
}

/// `db.name` of a changed table or sequence. `None` for a new field, and for a
/// name with no database.
fn changed(name: &NewName) -> Option<Changed<'_>> {
    if name.field.is_some() {
        return None;
    }
    let (database, table) = name.table.split_once('.')?;
    let space = if name.sequence {
        LookupSpace::Sequence
    } else {
        LookupSpace::Table
    };
    Some(Changed {
        space,
        database: fold_atom(database),
        name: table,
    })
}

/// Whether a table of the databases of `scope` has the exact name `name`.
fn exact_table(schema: &Schema, scope: &KeyScope, name: &OxablAtom) -> bool {
    let mut tables = schema.tables_named(name).iter();
    match scope {
        KeyScope::Any | KeyScope::Runtime => tables.next().is_some(),
        KeyScope::In(database) => schema
            .database_named(database)
            .is_some_and(|database| tables.any(|&id| schema.database_of(id) == database)),
    }
}

/// The id in `new` of the table `id` of `old`: its `db.name`.
fn moved_table(old: &Schema, new: &Schema, id: TableId) -> Option<TableId> {
    if id.is_builtin() {
        return Some(id);
    }
    let name = &old.get_by_id(id)?.name;
    let key = old.qualified_key(id);
    let mut named = new.tables_named(name).iter();
    named
        .find(|&&found| new.qualified_key(found) == key)
        .copied()
}

/// `binding` of `old` in the ids of `new`. A bound table that `new` lacks
/// leaves the answer not known.
fn moved_binding(old: &Schema, new: &Schema, binding: &Binding) -> Binding {
    match binding {
        Binding::None => Binding::None,
        Binding::Unknown => Binding::Unknown,
        Binding::Bound(id) => moved_table(old, new, *id).map_or(Binding::Unknown, Binding::Bound),
        Binding::Many(ids) => {
            let moved = ids.iter().map(|&id| moved_table(old, new, id));
            moved
                .collect::<Option<_>>()
                .map_or(Binding::Unknown, Binding::Many)
        }
    }
}

fn after(old: &Schema, new: &Schema, row: &LookupRow) -> After {
    match row.key.space {
        LookupSpace::Table => {
            let binding = moved_binding(old, new, &row.binding);
            match relookup_table(new, &row.key, &binding) {
                None => After::Nothing,
                Some(TableResolution::One(id)) => After::One(SchemaName::Table(id)),
                Some(TableResolution::Ambiguous { .. }) => After::Ambiguous,
                Some(TableResolution::Uncertain { .. } | TableResolution::NotKnown { .. }) => {
                    After::Unsure
                }
            }
        }
        LookupSpace::Sequence => after_sequence(new, row),
    }
}

fn after_sequence(new: &Schema, row: &LookupRow) -> After {
    let scope = match &row.key.scope {
        KeyScope::Any | KeyScope::Runtime => DatabaseScope::Any,
        KeyScope::In(database) => match new.database_named(database) {
            Some(database) => DatabaseScope::In(database),
            None => return After::Unsure,
        },
    };
    let answer = new.lookup_sequence(&row.key.written, scope);
    if answer.no_file {
        return After::Unsure;
    }
    match answer.lookup {
        Lookup::One(id) => After::One(SchemaName::Sequence(id)),
        Lookup::Ambiguous { .. } => After::Ambiguous,
        Lookup::NotKnown { .. } => After::Unsure,
        Lookup::None => After::Nothing,
    }
}

/// The `db.name` key of an object of `schema`.
fn object_key(schema: &Schema, object: SchemaName) -> &OxablAtom {
    match object {
        SchemaName::Table(id) => schema.qualified_key(id),
        SchemaName::Sequence(id) => schema.qualified_sequence_key(id),
    }
}

/// What the change from `old` to `new` does to the use of `row`, or `None`
/// when the use keeps its meaning.
fn verdict(old: &Schema, new: &Schema, row: &LookupRow) -> Option<ConflictKind> {
    if matches!(row.answered, Answered::Unsure(_)) || row.binding == Binding::Unknown {
        return Some(ConflictKind::Unsure);
    }
    match (&row.answered, after(old, new, row)) {
        (_, After::Unsure) | (Answered::Unsure(_), _) => Some(ConflictKind::Unsure),
        (Answered::One(before), After::One(now)) => {
            let same = object_key(old, *before) == object_key(new, now);
            (!same).then_some(ConflictKind::Rebinds)
        }
        (Answered::One(_) | Answered::Ambiguous(_), After::Nothing) => Some(ConflictKind::Breaks),
        (Answered::Ambiguous(_), After::Ambiguous) | (Answered::None, After::Nothing) => None,
        (Answered::One(_) | Answered::None, After::Ambiguous) => Some(ConflictKind::Ambiguous),
        (Answered::Ambiguous(_) | Answered::None, After::One(_)) => Some(ConflictKind::Rebinds),
    }
}

/// What the use of `row` means now: the `db.name` of its one object, or else
/// the name as written.
fn resolved(schema: &Schema, row: &LookupRow) -> String {
    match row.answered {
        Answered::One(SchemaName::Table(id)) => schema.qualified_name(id).to_string(),
        Answered::One(SchemaName::Sequence(id)) => sequence_name(schema, id),
        Answered::Unsure(_) | Answered::Ambiguous(_) | Answered::None => row.written.to_string(),
    }
}

fn sequence_name(schema: &Schema, id: SequenceId) -> String {
    schema.qualified_sequence_key(id).to_string()
}

impl UsageIndex {
    fn lookup_keys(&self) -> &LookupKeys {
        self.lookup_keys.get_or_init(|| {
            let mut keys = LookupKeys::default();
            for (part, usage) in self.parts.iter().enumerate() {
                for (at, row) in rows(&usage.lookups) {
                    let key = &row.key;
                    let found = (key.space, key.scope.clone(), key.written.clone());
                    keys.entry(found).or_default().push(RowRef {
                        part: at_u32(part),
                        row: at_u32(at),
                    });
                }
            }
            keys
        })
    }

    /// The lookup rows whose name the change of `name` can move. A written
    /// name that is the exact name of a table of its databases before and
    /// after keeps it whatever a longer name does, so it is left out.
    ///
    /// `read` holds the keys that an earlier name of the change read: the rows
    /// of a key are given once, so the work of many names is their lookups and
    /// the rows they reach, not the rows for each name.
    fn probe(
        &self,
        old: &Schema,
        new: &Schema,
        name: &Changed<'_>,
        read: &mut FxHashSet<Asked>,
    ) -> Vec<RowRef> {
        let folded = fold_atom(name.name);
        let scopes = [KeyScope::Any, KeyScope::In(name.database.clone())];
        let mut found = Vec::new();
        let mut take = |scope: &KeyScope, written: OxablAtom| {
            let key = (name.space, scope.clone(), written);
            let rows = self.lookup_keys().get(&key);
            if rows.is_some() && !read.contains(&key) {
                found.extend(rows.into_iter().flatten().copied());
                read.insert(key);
            }
        };
        // A sequence name takes no abbreviation.
        let shortest = match name.space {
            LookupSpace::Table => 1,
            LookupSpace::Sequence => folded.len(),
        };
        for length in shortest..=folded.len() {
            let Some(written) = folded.get(..length) else {
                continue;
            };
            let written = OxablAtom::from(written);
            for scope in &scopes {
                let keeps = length < folded.len()
                    && exact_table(old, scope, &written)
                    && exact_table(new, scope, &written);
                if !keeps {
                    take(scope, written.clone());
                }
            }
        }
        if name.space == LookupSpace::Table {
            take(&KeyScope::Runtime, folded);
        }
        found
    }

    /// The uses that the change from `old` to `new` moves, for the tables and
    /// sequences of `names`. A use is listed once, under the first name whose
    /// probe reaches it, and not at all when it keeps its meaning.
    pub(super) fn judged(
        &self,
        old: &Schema,
        new: &Schema,
        names: &[NewName],
        out: &mut Vec<Conflict>,
    ) {
        let mut read = FxHashSet::default();
        // An include that a program reads twice gives two rows at one place.
        let mut seen: FxHashSet<(u32, u16, u32)> = FxHashSet::default();
        for name in names {
            let Some(apart) = changed(name) else {
                continue;
            };
            let from = out.len();
            for at in self.probe(old, new, &apart, &mut read) {
                count_row();
                let row = &self.part(at).lookups[at.row as usize];
                let Some(kind) = verdict(old, new, row) else {
                    continue;
                };
                if !seen.insert((at.part, row.place.file, row.place.start)) {
                    continue;
                }
                out.push(Conflict {
                    name: name.clone(),
                    kind,
                    root: self.root_of(at.part).to_path_buf(),
                    unit: self.unit_label(at.part, row.unit),
                    place: self.place(at.part, row.place),
                    written: row.written.to_string(),
                    resolved: resolved(old, row),
                });
            }
            out[from..].sort_by(|a, b| {
                (&a.root, &a.place.path, a.place.start).cmp(&(
                    &b.root,
                    &b.place.path,
                    b.place.start,
                ))
            });
        }
    }

    /// The schema of `schema` with the new tables and sequences of `names`, or
    /// `None` when no use is near one of them: the copy is not made for a
    /// change that reaches nothing.
    pub(super) fn with_new_names(&self, schema: &Schema, names: &[NewName]) -> Option<Schema> {
        let probed = names.iter().filter_map(changed);
        let mut read = FxHashSet::default();
        let near = probed
            .into_iter()
            .any(|name| !self.probe(schema, schema, &name, &mut read).is_empty());
        if !near {
            return None;
        }
        let of = |sequence: bool| {
            let listed = names
                .iter()
                .filter(move |name| name.field.is_none() && name.sequence == sequence);
            listed.map(|name| name.table.as_str()).collect::<Vec<_>>()
        };
        Some(schema.with_names(&of(false), &of(true)))
    }
}
