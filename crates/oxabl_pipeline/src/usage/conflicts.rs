//! [`UsageIndex::abbreviation_conflicts`]: the uses that a new table or field
//! name makes ambiguous, or silently rebinds.
//!
//! ABL accepts a unique leading part of a table or field name. A new name can
//! change what a written part means. The compiler's results (a field
//! `CustNa` added beside `CustName` and `CustNum`):
//!
//! - `customer.CustN` is a prefix of two names now: refused ([`Ambiguous`]);
//! - `customer.CustNa` was a prefix of `CustName` and is the new field now:
//!   the exact name wins and the use rebinds silently ([`Rebinds`]);
//! - `customer.CustNam` is still a prefix of one name: no conflict;
//! - a use written in full never conflicts.
//!
//! The same holds for a new table. An unqualified field use of another table
//! in a unit that also reads the new field's table can mean either, when the
//! written part is a prefix of the new name or the new name itself: the
//! compiler's answer is not known, so the use is [`Unsure`]. The analysis
//! resolves an unqualified use only when it is written in full, so in
//! practice that is a use of a field whose name the new field takes.
//!
//! [`Ambiguous`]: ConflictKind::Ambiguous
//! [`Rebinds`]: ConflictKind::Rebinds
//! [`Unsure`]: ConflictKind::Unsure

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};

use oxabl_schema::{KeyScope, LookupKind, Schema, TableId};
use rustc_hash::{FxHashMap, FxHashSet};

use super::UsageIndex;
use super::index::{PlaceUsage, RowRef, count_row};
use crate::schema_document::object_table;

/// A name a schema change adds or removes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NewName {
    /// The table, or the sequence: `db.name` with two or more databases.
    pub table: String,
    /// `None` is a table or a sequence.
    pub field: Option<String>,
    /// The name is that of a sequence. One database has no sequence check.
    pub sequence: bool,
}

/// What the new name does to a use.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ConflictKind {
    /// The written part is a prefix of the new name and of the old one: the
    /// compiler refuses it.
    Ambiguous,
    /// The written part is the new name: it silently means the new one.
    Rebinds,
    /// The compiler's answer is not known.
    Unsure,
    /// The name means nothing after the change: the compiler refuses it.
    Breaks,
}

/// One use that a new name changes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Conflict {
    pub name: NewName,
    pub kind: ConflictKind,
    pub root: PathBuf,
    pub unit: String,
    pub place: PlaceUsage,
    /// The name as written.
    pub written: String,
    /// The name it means now.
    pub resolved: String,
}

/// The uses that the removal of names moves, with two or more databases.
impl UsageIndex {
    /// The uses that a change of names moves: one row for each new name that
    /// reaches a use, then one for each use that only a removed table or
    /// sequence moves.
    pub fn change_conflicts(
        &self,
        old: &Schema,
        new: &Schema,
        added: &[NewName],
        removed: &[NewName],
    ) -> Vec<Conflict> {
        let at = |conflict: &Conflict| {
            let place = &conflict.place;
            let field = conflict.name.field.is_some();
            (
                conflict.root.clone(),
                place.path.clone(),
                place.start,
                field,
            )
        };
        let mut out = self.abbreviation_conflicts(old, added);
        let mut listed: FxHashSet<_> = out.iter().map(at).collect();
        let removal = self.removal_conflicts(old, new, removed);
        out.extend(removal.into_iter().filter(|c| listed.insert(at(c))));
        out
    }

    /// The uses that the change from `old` to `new`, which removes the tables
    /// and sequences of `removed`, moves: a use of a removed name, and a use
    /// that a removal frees for another object or makes ambiguous. One probe of
    /// the lookup rows for each name; the rows are made once. Empty with one
    /// database.
    pub fn removal_conflicts(
        &self,
        old: &Schema,
        new: &Schema,
        removed: &[NewName],
    ) -> Vec<Conflict> {
        let mut out = Vec::new();
        if old.is_multi() && new.is_multi() {
            self.judged(old, new, removed, &mut out);
        }
        out
    }
}

/// What a change of the layout of the databases can move.
impl UsageIndex {
    /// For each root, how many names a change of layout can move: every lookup
    /// row but one written with a logical name that `kept` holds, which moves
    /// only when the tables of that database change. A root whose rows were cut
    /// is listed, because a name of it can be among the cut ones.
    pub fn names_a_layout_moves(&self, kept: impl Fn(&str) -> bool) -> Vec<(PathBuf, usize)> {
        let mut found: BTreeMap<&Path, BTreeSet<(u32, u16, u32)>> = BTreeMap::new();
        for part in &self.parts {
            let Some(root) = part.root() else { continue };
            if part.truncated {
                found.entry(root).or_default();
            }
            for row in &part.lookups {
                count_row();
                let key = &row.key;
                let stays = key.via.is_none()
                    && key.kind != LookupKind::Runtime
                    && !key.written.as_str().starts_with('_')
                    && matches!(&key.scope, KeyScope::In(database) if kept(database.as_str()));
                if !stays {
                    let at = (row.unit, row.place.file, row.place.start);
                    found.entry(root).or_default().insert(at);
                }
            }
        }
        found
            .into_iter()
            .map(|(root, names)| (root.to_path_buf(), names.len()))
            .collect()
    }
}

/// Whether `written` is a prefix of `name`, ASCII case ignored.
fn is_prefix(written: &str, name: &str) -> bool {
    !written.is_empty()
        && name
            .as_bytes()
            .get(..written.len())
            .is_some_and(|head| head.eq_ignore_ascii_case(written.as_bytes()))
}

/// What the new name `new` does to a use written `written` that means `old`,
/// or `None` for a use it leaves alone.
fn judge(written: &str, old: &str, new: &str) -> Option<ConflictKind> {
    if !is_prefix(written, new) || written.len() > new.len() {
        return None;
    }
    if written.len() == new.len() {
        return (old.len() > new.len()).then_some(ConflictKind::Rebinds);
    }
    (written.len() < old.len() && is_prefix(written, old)).then_some(ConflictKind::Ambiguous)
}

/// A use that a name changes, before it is placed.
struct Found<'a> {
    name: &'a NewName,
    at: RowRef,
    unit: u32,
    place: super::UsagePlace,
    written: String,
    resolved: &'a str,
}

impl UsageIndex {
    /// The uses that the new names change, in the order of the names, then of
    /// the files. The work for a new field is one lookup of its table and the
    /// field rows of that table, then the field rows of the units that read
    /// the table; for a new table, the table-name rows.
    ///
    /// With two or more databases, the tables and sequences are those that the
    /// lookup keys of the uses reach, judged under the schema with the new
    /// names; one use is one row.
    pub fn abbreviation_conflicts(&self, schema: &Schema, new: &[NewName]) -> Vec<Conflict> {
        let after = self.after_new_names(schema, new);
        self.conflicts_under(schema, after.as_ref(), new)
    }

    /// The [`Self::abbreviation_conflicts`] of each name of `new`, in order. A
    /// use that two names reach is listed for both, and every name is judged
    /// under one schema, which holds all of them.
    pub fn conflicts_of_each(&self, schema: &Schema, new: &[NewName]) -> Vec<Vec<Conflict>> {
        let after = self.after_new_names(schema, new);
        let each = new.iter().map(std::slice::from_ref);
        each.map(|name| self.conflicts_under(schema, after.as_ref(), name))
            .collect()
    }

    fn after_new_names(&self, schema: &Schema, new: &[NewName]) -> Option<Schema> {
        schema
            .is_multi()
            .then(|| self.with_new_names(schema, new))
            .flatten()
    }

    fn conflicts_under(
        &self,
        schema: &Schema,
        after: Option<&Schema>,
        new: &[NewName],
    ) -> Vec<Conflict> {
        let mut out = Vec::new();
        if let Some(after) = after {
            self.judged(schema, after, new, &mut out);
        }
        for name in new {
            let from = out.len();
            match &name.field {
                Some(field) => self.field_conflicts(schema, name, field, &mut out),
                None if !schema.is_multi() && !name.sequence => {
                    self.table_conflicts(schema, name, &mut out);
                }
                None => {}
            }
            out[from..].sort_by(|a, b| {
                (&a.root, &a.place.path, a.place.start).cmp(&(
                    &b.root,
                    &b.place.path,
                    b.place.start,
                ))
            });
        }
        out
    }

    fn field_conflicts(
        &self,
        schema: &Schema,
        name: &NewName,
        field: &str,
        out: &mut Vec<Conflict>,
    ) {
        // The table of a new field is named in full: a table that a document
        // adds is no abbreviation of one of the pass.
        let Some(table) = object_table(schema, &name.table) else {
            return;
        };
        let Some(def) = schema.get_by_id(table) else {
            return;
        };
        let Some(slot) = self.slots.get(&table) else {
            return;
        };
        for at in &slot.fields {
            count_row();
            let part = self.part(*at);
            let row = &part.fields[at.row as usize];
            let Some(old) = def.fields.get(usize::from(row.field)) else {
                continue;
            };
            let written = part.written_field(at.row as usize, &old.display_name);
            if let Some(kind) = judge(&written, &old.display_name, field) {
                let found = Found {
                    name,
                    at: *at,
                    unit: row.unit,
                    place: row.place,
                    written,
                    resolved: &old.display_name,
                };
                out.push(self.conflict(kind, found));
            }
        }
        self.unsure_field_uses(schema, name, table, out);
    }

    /// Unqualified field uses of other tables in the units that read `table`.
    fn unsure_field_uses(
        &self,
        schema: &Schema,
        name: &NewName,
        table: TableId,
        out: &mut Vec<Conflict>,
    ) {
        let Some(field) = name.field.as_deref() else {
            return;
        };
        let Some(slot) = self.slots.get(&table) else {
            return;
        };
        let mut seen: Option<(u32, u32)> = None;
        for effect in &slot.effects {
            let unit = self.part(*effect).effects[effect.row as usize].unit;
            if seen == Some((effect.part, unit)) {
                continue;
            }
            seen = Some((effect.part, unit));
            let part = self.part(*effect);
            let Some(unit_row) = part.units.get(unit as usize) else {
                continue;
            };
            let (from, to) = (unit_row.fields.0 as usize, unit_row.fields.1 as usize);
            for at in from..to {
                count_row();
                let row = &part.fields[at];
                if row.qualified || row.table == table {
                    continue;
                }
                let Some(old) = schema
                    .get_by_id(row.table)
                    .and_then(|def| def.fields.get(usize::from(row.field)))
                else {
                    continue;
                };
                let written = part.written_field(at, &old.display_name);
                if is_prefix(&written, field) {
                    let place = RowRef {
                        part: effect.part,
                        row: super::index::at_u32(at),
                    };
                    let found = Found {
                        name,
                        at: place,
                        unit: row.unit,
                        place: row.place,
                        written,
                        resolved: &old.display_name,
                    };
                    out.push(self.conflict(ConflictKind::Unsure, found));
                }
            }
        }
    }

    fn table_conflicts(&self, schema: &Schema, name: &NewName, out: &mut Vec<Conflict>) {
        let words = self.table_words(schema);
        let new = name.table.to_ascii_lowercase();
        // A use is changed only when what it wrote is a prefix of the new name,
        // so the uses are those whose written text is one of its prefixes.
        for length in 1..=new.len() {
            let Some(written) = new.get(..length) else {
                continue;
            };
            for at in words.get(written).into_iter().flatten() {
                count_row();
                self.judge_table_use(schema, name, *at, out);
            }
        }
    }

    fn judge_table_use(
        &self,
        schema: &Schema,
        name: &NewName,
        at: RowRef,
        out: &mut Vec<Conflict>,
    ) {
        let part = self.part(at);
        let row = &part.tables[at.row as usize];
        let Some(def) = schema.get_by_id(row.table) else {
            return;
        };
        let written = part.written_table(at.row as usize, &def.display_name);
        if let Some(kind) = judge(&written, &def.display_name, &name.table) {
            let found = Found {
                name,
                at,
                unit: row.unit,
                place: row.place,
                written,
                resolved: &def.display_name,
            };
            out.push(self.conflict(kind, found));
        }
    }

    /// The table-name rows by the text they wrote, folded: one walk over every
    /// row, on the first call. The index belongs to one schema revision, so the
    /// schema the first call reads is the schema of every call.
    fn table_words(&self, schema: &Schema) -> &FxHashMap<Box<str>, Vec<RowRef>> {
        self.table_words.get_or_init(|| {
            let mut words: FxHashMap<Box<str>, Vec<RowRef>> = FxHashMap::default();
            for slot in self.slots.values() {
                for at in &slot.tables {
                    count_row();
                    let part = self.part(*at);
                    let row = &part.tables[at.row as usize];
                    let Some(def) = schema.get_by_id(row.table) else {
                        continue;
                    };
                    let written = part.written_table(at.row as usize, &def.display_name);
                    words
                        .entry(written.to_ascii_lowercase().into_boxed_str())
                        .or_default()
                        .push(*at);
                }
            }
            words
        })
    }

    fn conflict(&self, kind: ConflictKind, found: Found<'_>) -> Conflict {
        Conflict {
            name: found.name.clone(),
            kind,
            root: self.root_of(found.at.part).to_path_buf(),
            unit: self.unit_label(found.at.part, found.unit),
            place: self.place(found.at.part, found.place),
            written: found.written,
            resolved: found.resolved.to_string(),
        }
    }
}
