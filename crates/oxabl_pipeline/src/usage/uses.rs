//! What a client shows beside a table, a field or an index of the schema: the
//! counts of a hover ([`usage_line`]) and the answers that the `.df` rules ask
//! for ([`UsageUses`], an adapter for [`SchemaUses`]).
//!
//! Both read the last workspace pass and never start one.

use std::borrow::Cow;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_lint::{SchemaObject, SchemaUses};
use oxabl_schema::{DatabaseScope, Lookup, Schema, TableId, fold_atom};
use rustc_hash::FxHashSet;

use super::index::{PlaceUsage, RowRef, rows};
use super::{AccessRow, ConflictKind, NewName, PlaceLines, UsageCounts, UsageIndex};
use crate::ReverseGraph;
use crate::reverse::Subject;

/// The tables that `name` can mean when it does not name one of them, as
/// `database.table` each, and whether the list was cut. Empty with one database.
#[must_use]
pub fn table_candidates(schema: &Schema, name: &str) -> (Vec<String>, bool) {
    let scoped = schema.is_multi().then(|| scoped(schema, None, name));
    let Some((scope, name)) = scoped.flatten() else {
        return (Vec::new(), false);
    };
    match schema.lookup_table(&fold_atom(name), scope).lookup {
        Lookup::Ambiguous {
            candidates,
            truncated,
        }
        | Lookup::NotKnown {
            candidates,
            truncated,
            ..
        } => {
            let names = candidates.iter();
            let names = names.map(|&id| schema.qualified_name(id).to_string());
            (names.collect(), truncated)
        }
        Lookup::One(_) | Lookup::None => (Vec::new(), false),
    }
}

/// The scope that `database` names, and the table part of `name`. With two or
/// more databases a name with no `database` can carry it as `database.table`.
/// `None` for a database the schema does not have.
fn scoped<'a>(
    schema: &Schema,
    database: Option<&str>,
    name: &'a str,
) -> Option<(DatabaseScope, &'a str)> {
    let (database, name) = match (database, name.split_once('.')) {
        (None, Some((database, table))) if schema.is_multi() => (Some(database), table),
        _ => (database, name),
    };
    let scope = match database {
        Some(database) => DatabaseScope::In(schema.database_named(&fold_atom(database))?),
        None => DatabaseScope::Any,
    };
    Some((scope, name))
}

/// The one table that `name` or a unique abbreviation of it means, in
/// `database` when it is given. `None` when no table or more than one answers.
#[must_use]
pub fn resolve_table_name(schema: &Schema, database: Option<&str>, name: &str) -> Option<TableId> {
    let (scope, name) = scoped(schema, database, name)?;
    match schema.lookup_table(&fold_atom(name), scope).lookup {
        Lookup::One(id) => Some(id),
        Lookup::Ambiguous { .. } | Lookup::NotKnown { .. } | Lookup::None => None,
    }
}

/// [`resolve_table_name`] of a name written in full: no abbreviation.
pub(crate) fn exact_table(schema: &Schema, database: Option<&str>, name: &str) -> Option<TableId> {
    let id = resolve_table_name(schema, database, name)?;
    let (_, table) = scoped(schema, database, name)?;
    (schema.get_by_id(id)?.name == fold_atom(table)).then_some(id)
}

/// The line a hover adds about the table `table`, or about its field `field`
/// when it is given, from the last workspace pass `index` made with `schema`:
/// `Used in 2 units: 1 read, 1 write (last workspace pass)`. A field that is
/// not in the table gives no line. A name that no unit uses says so, and says
/// why that is no proof: a file the pass could not read, or code that it cannot
/// analyse (a dynamic query).
#[must_use]
pub fn usage_line(
    index: &UsageIndex,
    schema: &Schema,
    table: TableId,
    field: Option<&str>,
) -> Option<String> {
    let def = schema.get_by_id(table)?;
    let counts = match field {
        None => index.table_counts(table),
        Some(name) => {
            let found = def.field(name)?;
            let at = def.fields.iter().position(|f| std::ptr::eq(f, found))?;
            index.field_counts(table, at)
        }
    };
    Some(describe(counts, gap_of(index)))
}

/// Add the line of [`usage_line`] to `markdown`, the hover text of a table or a
/// field of the schema ([`crate::schema_hover::subject`] says which). Any other
/// text is left as it is.
pub fn add_usage_line(markdown: &mut String, index: &UsageIndex, schema: &Schema) {
    let Some((table, field)) = crate::schema_hover::subject(markdown) else {
        return;
    };
    // The names are exact: the title of a hover holds the full name, and a
    // `.df` document can add a name that is the start of one of the pass.
    let Some(id) = exact_table(schema, None, &table) else {
        return;
    };
    if let Some(line) = usage_line(index, schema, id, field.as_deref()) {
        markdown.push_str("\n\n");
        markdown.push_str(&line);
    }
}

/// What keeps a pass from proving that a name is unused.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Doubt {
    None,
    /// Code that the rows cannot show: a dynamic query, a skipped statement,
    /// a name with no place.
    Code,
    /// A file that the pass could not analyse.
    Files,
}

fn gap_of(index: &UsageIndex) -> Doubt {
    if index.has_unanalysed() {
        Doubt::Files
    } else if index.has_gaps() {
        Doubt::Code
    } else {
        Doubt::None
    }
}

fn describe(counts: UsageCounts, doubt: Doubt) -> String {
    if counts.units == 0 {
        let more = match doubt {
            Doubt::None => "",
            Doubt::Code => ", and some code cannot be analysed",
            Doubt::Files => ", and some files could not be read",
        };
        return format!("No use found in the last workspace pass{more}");
    }
    let units = if counts.units == 1 { "unit" } else { "units" };
    format!(
        "Used in {} {units}: {} read, {} write (last workspace pass)",
        counts.units, counts.read, counts.write
    )
}

/// The places of the uses of one object, as `path:line`.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ShownUses {
    pub places: Vec<String>,
    /// The places that name the field through a temp-table that copies it.
    pub copies: Vec<String>,
    /// How many places there are of both kinds, shown or not.
    pub total: usize,
}

/// The places of the code that use one object of the schema, from one pass.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ObjectUses {
    /// The first places, in the order of their path and position, at most the
    /// `limit` that was asked.
    pub places: Vec<PlaceUsage>,
    /// How many distinct places use the object. A place that a gap of the pass
    /// can hide is not counted, so this can be too low; a `USE-INDEX` operand
    /// with the name of a field is counted as a use of that field, so it can be
    /// too high.
    pub total: usize,
}

impl UsageIndex {
    /// The places that use `object`, read from the rows of its table only. With
    /// two or more databases the table of `object` is `database.table`, or a
    /// name that one database holds.
    ///
    /// - A table: a statement on it, a field of it, a statement on a record of
    ///   it and a table name that stands for it.
    /// - A field: a reference to it, and a statement that covers it as part of
    ///   a record (`BUFFER-COPY`, `EXPORT`).
    /// - An index: a search that chooses it, `USE-INDEX` included.
    ///
    /// A place is one `(file, start, end)`: a use in an include that two roots
    /// expand is one place. For a table, a statement that holds a written name
    /// of it is listed at the name, and `table.field` at the table. A use in
    /// text that no file wrote has no place and
    /// is not counted. `None` when the schema has no such object, and for a
    /// sequence (the rows hold none; the graph of the pass has them).
    pub fn object_uses(
        &self,
        schema: &Schema,
        object: &SchemaObject<'_>,
        limit: usize,
    ) -> Option<ObjectUses> {
        let found = self.object_rows(schema, object)?;
        let placed = self.placed(found, matches!(object, SchemaObject::Table(_)));
        Some(ObjectUses {
            total: placed.len(),
            places: placed
                .iter()
                .take(limit)
                .map(|&(at, place, _)| self.place(at.part, place))
                .collect(),
        })
    }

    /// The rows that use `object`, or `None` when the schema has no such
    /// object.
    fn object_rows(&self, schema: &Schema, object: &SchemaObject<'_>) -> Option<Vec<FoundRow>> {
        let (table, wanted) = match *object {
            SchemaObject::Table(name) => (name, Wanted::Table),
            SchemaObject::Field { table, name } => (table, Wanted::Field(name)),
            SchemaObject::Index { table, name } => (table, Wanted::Index(name)),
            SchemaObject::Sequence(_) => return None,
        };
        let id = exact_table(schema, None, table)?;
        let def = schema.get_by_id(id)?;
        let position = match wanted {
            Wanted::Table => 0,
            Wanted::Field(name) => {
                let found = def.field(name)?;
                def.fields.iter().position(|f| std::ptr::eq(f, found))?
            }
            Wanted::Index(name) => def
                .indexes
                .iter()
                .position(|row| row.display_name.eq_ignore_ascii_case(name))?,
        };
        let position = u16::try_from(position).ok()?;
        let mut found: Vec<FoundRow> = Vec::new();
        if let Some(slot) = self.slots.get(&id) {
            self.collect_object_rows(slot, (wanted, position), &mut found);
        }
        Some(found)
    }

    /// The rows that name `object`, a field, and do not access it: the
    /// program does not compile without the field. `copy` chooses the names
    /// through a temp-table that copies it, else those of `EXCEPT` lists.
    /// Empty for any other object.
    fn name_rows(&self, schema: &Schema, object: &SchemaObject<'_>, copy: bool) -> Vec<FoundRow> {
        let SchemaObject::Field { table, name } = *object else {
            return Vec::new();
        };
        let Some((id, def)) =
            exact_table(schema, None, table).and_then(|id| Some((id, schema.get_by_id(id)?)))
        else {
            return Vec::new();
        };
        let position = def
            .field(name)
            .and_then(|found| def.fields.iter().position(|f| std::ptr::eq(f, found)));
        let (Some(position), Some(slot)) = (position, self.slots.get(&id)) else {
            return Vec::new();
        };
        slot.names
            .iter()
            .filter_map(|at| {
                let row = &self.part(*at).names[at.row as usize];
                let wanted = row.copy == copy && usize::from(row.field) == position;
                wanted.then_some((*at, row.place, Held::Field, true))
            })
            .collect()
    }

    /// The roots with a row that uses the field `table.field`: a reference to
    /// it, or a statement that covers it as part of a record. In the order of
    /// the paths, each once. `None` when the schema has no such field.
    pub fn field_roots(&self, schema: &Schema, table: &str, field: &str) -> Option<Vec<PathBuf>> {
        let id = exact_table(schema, None, table)?;
        let def = schema.get_by_id(id)?;
        let found = def.field(field)?;
        let position = def.fields.iter().position(|f| std::ptr::eq(f, found))?;
        let position = u16::try_from(position).ok()?;
        let mut parts: Vec<u32> = Vec::new();
        if let Some(slot) = self.slots.get(&id) {
            let mut found: Vec<FoundRow> = Vec::new();
            self.collect_object_rows(slot, (Wanted::Field(field), position), &mut found);
            parts.extend(found.iter().map(|(at, _, _, _)| at.part));
        }
        parts.sort_unstable();
        parts.dedup();
        let mut roots: Vec<PathBuf> = parts
            .into_iter()
            .map(|part| self.root_of(part).to_path_buf())
            .collect();
        roots.sort();
        roots.dedup();
        Some(roots)
    }

    /// The rows of `slot` that use the object, with their places.
    fn collect_object_rows(
        &self,
        slot: &super::index::TableSlot,
        (wanted, position): (Wanted<'_>, u16),
        found: &mut Vec<FoundRow>,
    ) {
        let table = matches!(wanted, Wanted::Table);
        if table || matches!(wanted, Wanted::Index(_)) {
            for (_, at) in rows(&slot.effects) {
                let row = &self.part(*at).effects[at.row as usize];
                let chooses = matches!(
                    row.access,
                    Some(AccessRow::Index { index, .. }) if index == position
                );
                if table || chooses {
                    found.push((*at, row.place, Held::Statement, !row.no_file));
                }
            }
        }
        if table || matches!(wanted, Wanted::Field(_)) {
            for (_, at) in rows(&slot.fields) {
                let row = &self.part(*at).fields[at.row as usize];
                if table || row.field == position {
                    found.push((*at, row.place, Held::Field, !row.no_file));
                }
            }
            for (_, at) in rows(&slot.records) {
                let row = &self.part(*at).records[at.row as usize];
                if table || row.covers(position) {
                    found.push((*at, row.place, Held::Statement, true));
                }
            }
        }
        if table {
            for (_, at) in rows(&slot.tables) {
                let row = &self.part(*at).tables[at.row as usize];
                found.push((*at, row.place, Held::Name, !row.no_file));
            }
        }
    }

    /// The distinct places of `found`, sorted by path and position, and
    /// whether a row is certain of each.
    fn placed(&self, found: Vec<FoundRow>, table: bool) -> Vec<(RowRef, super::UsagePlace, bool)> {
        let mut placed: Vec<Placed<'_>> = found
            .into_iter()
            .filter(|(_, place, _, _)| !place.is_none())
            .filter_map(|(at, place, held, certain)| {
                let file = self.part(at).files.get(usize::from(place.file))?;
                Some((
                    file.as_path(),
                    place.start,
                    place.end,
                    at,
                    place,
                    held,
                    certain,
                ))
            })
            .collect();
        placed.sort_by(|a, b| (a.0, a.1, a.2).cmp(&(b.0, b.1, b.2)));
        if table {
            drop_around_names(&mut placed);
        }
        placed.dedup_by(|next, kept| {
            let same = (next.0, next.1, next.2) == (kept.0, kept.1, kept.2);
            kept.6 |= same && next.6;
            same
        });
        placed
            .into_iter()
            .map(|(_, _, _, at, place, _, certain)| (at, place, certain))
            .collect()
    }
}

/// A row that uses an object: where it is, what its place covers, and whether
/// the row is certain of its table.
type FoundRow = (RowRef, super::UsagePlace, Held, bool);

/// A [`FoundRow`] with the file and the range of its place.
type Placed<'a> = (&'a Path, u32, u32, RowRef, super::UsagePlace, Held, bool);

/// What the place of a [`FoundRow`] covers.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Held {
    /// A statement or a record phrase.
    Statement,
    /// The written name of the table.
    Name,
    Field,
}

/// Drop from `placed`, sorted by path and position, the statements that hold a
/// written name of the table and the fields of `table.field`: the name is the
/// place of that use.
fn drop_around_names(placed: &mut Vec<Placed<'_>>) {
    // Names do not overlap, so their ends are in the order of their starts.
    let names: Vec<(&Path, u32, u32)> = placed
        .iter()
        .filter(|row| row.5 == Held::Name)
        .map(|row| (row.0, row.1, row.2))
        .collect();
    placed.retain(|&(path, start, end, _, _, held, _)| match held {
        Held::Name => true,
        Held::Statement => {
            let next = names.partition_point(|name| (name.0, name.1) < (path, start));
            !matches!(names.get(next), Some(name) if name.0 == path && name.2 <= end)
        }
        Held::Field => {
            let next = names.partition_point(|name| (name.0, name.1) < (path, start));
            let before = next.checked_sub(1).and_then(|at| names.get(at));
            !matches!(before, Some(name) if name.0 == path && name.2.checked_add(1) == Some(start))
        }
    });
}

/// What [`UsageIndex::object_uses`] looks for in the rows of a table.
#[derive(Clone, Copy)]
enum Wanted<'a> {
    Table,
    Field(&'a str),
    Index(&'a str),
}

/// Reads the text of a file, for the line of a use.
pub type ReadFile<'a> = &'a dyn Fn(&Path) -> Option<Arc<str>>;

/// The answers of the usage index to a `.df` rule: [`SchemaUses`] over one
/// pass. `root` is the directory that a place is shown relative to.
pub struct UsageUses<'a> {
    index: &'a UsageIndex,
    schema: &'a Schema,
    root: &'a Path,
    /// The lines of the files a place was shown for.
    lines: PlaceLines<'a>,
    /// The dependency graph of the same pass, which holds the uses of the
    /// sequences: the usage rows have none.
    graph: Option<&'a ReverseGraph>,
}

impl<'a> UsageUses<'a> {
    pub fn new(
        index: &'a UsageIndex,
        schema: &'a Schema,
        root: &'a Path,
        read: ReadFile<'a>,
    ) -> Self {
        UsageUses {
            index,
            schema,
            root,
            lines: PlaceLines::new(read),
            graph: None,
        }
    }

    /// `name` as [`UsageIndex::object_uses`] reads it: with `database`, when
    /// one is given and the schema has two or more.
    fn in_full<'n>(&self, database: Option<&str>, name: &'n str) -> Cow<'n, str> {
        match database {
            Some(database) if self.schema.is_multi() && !name.contains('.') => {
                Cow::Owned(format!("{database}.{name}"))
            }
            _ => Cow::Borrowed(name),
        }
    }

    /// Answer for sequences too, from the dependency graph of the same pass.
    #[must_use]
    pub fn with_graph(mut self, graph: &'a ReverseGraph) -> Self {
        self.graph = Some(graph);
        self
    }

    /// `path:line`, the path relative to the root when it is under it, or
    /// the path alone when the file cannot be read.
    fn place(&self, path: &Path, start: u32) -> String {
        let shown = path.strip_prefix(self.root).unwrap_or(path);
        self.lines.text(shown, path, start)
    }
}

impl SchemaUses for UsageUses<'_> {
    fn breaking_uses(
        &self,
        database: Option<&str>,
        new: &SchemaObject<'_>,
        limit: usize,
    ) -> (Vec<String>, usize) {
        let each = self.breaking_uses_of_each(database, std::slice::from_ref(new), limit);
        each.into_iter().next().unwrap_or_default()
    }

    fn breaking_uses_of_each(
        &self,
        database: Option<&str>,
        new: &[SchemaObject<'_>],
        limit: usize,
    ) -> Vec<(Vec<String>, usize)> {
        let asked: Vec<Option<NewName>> = new
            .iter()
            .map(|object| {
                let (table, field) = match *object {
                    SchemaObject::Table(name) => (name, None),
                    SchemaObject::Field { table, name } => (table, Some(name)),
                    // No rule asks what a new index or sequence name takes.
                    SchemaObject::Index { .. } | SchemaObject::Sequence(_) => return None,
                };
                Some(NewName {
                    table: self.in_full(database, table).into_owned(),
                    field: field.map(str::to_string),
                    sequence: false,
                })
            })
            .collect();
        let names: Vec<NewName> = asked.iter().flatten().cloned().collect();
        let mut found = self
            .index
            .conflicts_of_each(self.schema, &names)
            .into_iter();
        asked
            .iter()
            .map(|name| {
                let conflicts = name.as_ref().and_then(|_| found.next()).unwrap_or_default();
                // `Unsure` is a use the compiler's answer is not known for: it
                // is no use that would break.
                let known: Vec<_> = conflicts
                    .into_iter()
                    .filter(|conflict| conflict.kind != ConflictKind::Unsure)
                    .collect();
                let shown = known
                    .iter()
                    .take(limit)
                    .map(|conflict| self.place(&conflict.place.path, conflict.place.start))
                    .collect();
                (shown, known.len())
            })
            .collect()
    }

    fn object_uses(
        &self,
        database: Option<&str>,
        objects: &[SchemaObject<'_>],
        limit: usize,
    ) -> Vec<Option<(Vec<String>, usize)>> {
        self.places_and_copies(database, objects, limit)
            .into_iter()
            .map(|found| {
                let mut found = found?;
                found.places.append(&mut found.copies);
                Some((found.places, found.total))
            })
            .collect()
    }

    fn index_chosen(&self, database: Option<&str>, table: &str, index: &str) -> Option<bool> {
        let id = exact_table(self.schema, database, table)?;
        let choice = self.index.index_choice(self.schema, id, index)?;
        if choice.searches > 0 {
            return Some(true);
        }
        // A search that oxabl cannot place can choose any index: only a pass
        // with nothing of the kind can say that no search does.
        (!choice.undecided).then_some(false)
    }
}

/// A place that uses an object: its file, the offset of the use and whether it
/// is certain to use the object.
type UsedAt = (PathBuf, Option<u32>, bool);

impl UsageUses<'_> {
    /// The uses of each object of `objects`, with the copies of a field apart.
    /// The first `limit` of the two lists together are shown. With two or more
    /// databases the uses are those that break when all of `objects` go.
    pub fn places_and_copies(
        &self,
        database: Option<&str>,
        objects: &[SchemaObject<'_>],
        limit: usize,
    ) -> Vec<Option<ShownUses>> {
        let removal = self.removal(database, objects);
        objects
            .iter()
            .map(|object| {
                let (places, copies) = self.uses_of(database, object, removal.as_ref())?;
                Some(self.shown(places, copies, limit))
            })
            .collect()
    }

    /// The schema without the tables and sequences of `objects`, by which the
    /// uses that their removal moves are judged. `None` with one database, and
    /// when `objects` holds no table and no sequence.
    fn removal(&self, database: Option<&str>, objects: &[SchemaObject<'_>]) -> Option<Schema> {
        if !self.schema.is_multi() {
            return None;
        }
        let (mut tables, mut sequences) = (Vec::new(), Vec::new());
        for object in objects {
            match *object {
                SchemaObject::Table(name) => tables.push(self.in_full(database, name)),
                SchemaObject::Sequence(name) => sequences.push(self.in_full(database, name)),
                SchemaObject::Field { .. } | SchemaObject::Index { .. } => {}
            }
        }
        if tables.is_empty() && sequences.is_empty() {
            return None;
        }
        let tables: Vec<&str> = tables.iter().map(|name| &**name).collect();
        let sequences: Vec<&str> = sequences.iter().map(|name| &**name).collect();
        Some(self.schema.without_names(&tables, &sequences))
    }

    /// The uses of one object and, apart, the names of a field through a
    /// temp-table that copies it.
    fn uses_of(
        &self,
        database: Option<&str>,
        object: &SchemaObject<'_>,
        removal: Option<&Schema>,
    ) -> Option<(Vec<UsedAt>, Vec<UsedAt>)> {
        let mut copies = Vec::new();
        let found = match *object {
            SchemaObject::Sequence(name) => self.sequence_uses(database, name, removal)?,
            SchemaObject::Table(name) => {
                let name = self.in_full(database, name);
                let mut found = self.row_uses(&SchemaObject::Table(&name))?;
                found.extend(self.probed_uses(&name, false, removal));
                found
            }
            SchemaObject::Field { table, name } => {
                let table = self.in_full(database, table);
                let field = SchemaObject::Field {
                    table: &table,
                    name,
                };
                let mut found = self.row_uses(&field)?;
                found.extend(self.name_uses(&field, false));
                copies = self.name_uses(&field, true);
                found
            }
            SchemaObject::Index { table, name } => {
                let table = self.in_full(database, table);
                self.row_uses(&SchemaObject::Index {
                    table: &table,
                    name,
                })?
            }
        };
        Some((found, copies))
    }

    /// The places of the names of a field that do not access it.
    fn name_uses(&self, field: &SchemaObject<'_>, copy: bool) -> Vec<UsedAt> {
        self.used_at(self.index.name_rows(self.schema, field, copy), false)
    }

    /// The distinct places of `rows`, which use a table when `table` is set.
    fn used_at(&self, rows: Vec<FoundRow>, table: bool) -> Vec<UsedAt> {
        let placed = self.index.placed(rows, table);
        placed
            .into_iter()
            .map(|(at, place, certain)| {
                let place = self.index.place(at.part, place);
                (place.path, Some(place.start), certain)
            })
            .collect()
    }

    /// The places of the rows of a table, a field or an index.
    fn row_uses(&self, object: &SchemaObject<'_>) -> Option<Vec<UsedAt>> {
        let rows = self.index.object_rows(self.schema, object)?;
        Some(self.used_at(rows, matches!(object, SchemaObject::Table(_))))
    }

    /// The names that the removal of `removal` moves and that the probe of the
    /// removed `name` reaches. One that means the removed object is certain.
    fn probed_uses(&self, name: &str, sequence: bool, removal: Option<&Schema>) -> Vec<UsedAt> {
        let Some(after) = removal else {
            return Vec::new();
        };
        let removed = NewName {
            table: name.to_string(),
            field: None,
            sequence,
        };
        let conflicts = self.index.removal_conflicts(self.schema, after, &[removed]);
        conflicts
            .into_iter()
            .map(|conflict| {
                let certain = conflict.resolved.eq_ignore_ascii_case(name);
                (conflict.place.path, Some(conflict.place.start), certain)
            })
            .collect()
    }

    /// The first `limit` places of `places` and then `copies` as text, and
    /// their count. A copy on the line of a place is that place.
    fn shown(&self, places: Vec<UsedAt>, copies: Vec<UsedAt>, limit: usize) -> ShownUses {
        let places = self.one_for_each_line(places);
        let mut copies = self.one_for_each_line(copies);
        let line = |at: &UsedAt| at.1.and_then(|start| self.lines.line(&at.0, start));
        // Both lists are in the order of their path and position, so of their
        // line.
        copies.retain(|copy| {
            let at =
                places.partition_point(|place| (&place.0, line(place)) < (&copy.0, line(copy)));
            !places.get(at).is_some_and(|place| {
                place.0 == copy.0 && line(place).is_some() && line(place) == line(copy)
            })
        });
        let total = places.len() + copies.len();
        let left = limit.saturating_sub(places.len());
        let text = |found: &[UsedAt], limit: usize| -> Vec<String> {
            found
                .iter()
                .take(limit)
                .map(|at| self.use_text(at))
                .collect()
        };
        ShownUses {
            places: text(&places, limit),
            copies: text(&copies, left),
            total,
        }
    }

    /// `found` in order. A place is shown as `path:line`, so two names on one
    /// line are one place, certain when one of them is. With no line, the two
    /// cannot be told apart and both count.
    fn one_for_each_line(&self, mut found: Vec<UsedAt>) -> Vec<UsedAt> {
        found.sort();
        found.dedup_by(|next, kept| {
            let line = |at: &UsedAt| at.1.and_then(|start| self.lines.line(&at.0, start));
            let same = next.0 == kept.0
                && (next.1 == kept.1 || (line(next).is_some() && line(next) == line(kept)));
            kept.2 |= same && next.2;
            same
        });
        found
    }

    fn use_text(&self, (path, start, certain): &UsedAt) -> String {
        let mut text = match start {
            Some(start) => self.place(path, *start),
            None => path
                .strip_prefix(self.root)
                .unwrap_or(path)
                .display()
                .to_string(),
        };
        if !certain {
            text.push_str(" (not certain)");
        }
        text
    }

    /// The files that name the sequence, from the graph's edges of that name.
    /// The files that call `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE` can
    /// read any sequence and are not counted. `None` with no graph, and for a
    /// sequence the pass's schema does not have: the edge exists only for a
    /// name the schema resolved.
    fn sequence_uses(
        &self,
        database: Option<&str>,
        name: &str,
        removal: Option<&Schema>,
    ) -> Option<Vec<UsedAt>> {
        let graph = self.graph?;
        let (scope, plain) = scoped(self.schema, database, name)?;
        let found = self.schema.lookup_sequence(&fold_atom(plain), scope);
        let Lookup::One(id) = found.lookup else {
            return None;
        };
        let key = self.schema.qualified_sequence_name(id);
        let found = graph.dependents(&Subject::sequence(key));
        let mut edges: Vec<_> = found
            .all()
            .iter()
            .map(|edge| (edge.file.clone(), edge.span.map(|span| span.start)))
            .collect();
        edges.sort();
        edges.dedup();
        // The edges do not say which of them list the sequence as one of many:
        // the probe says it for the lines it reaches.
        let probed = self.probed_uses(&self.in_full(database, name), true, removal);
        let line = |path: &Path, start: Option<u32>| {
            let line = start.and_then(|start| self.lines.line(path, start));
            (path.to_path_buf(), line)
        };
        let reached: FxHashSet<_> = probed.iter().map(|at| line(&at.0, at.1)).collect();
        let mut uses: Vec<UsedAt> = edges
            .into_iter()
            .map(|(path, start)| {
                let certain = !reached.contains(&line(&path, start));
                (path, start, certain)
            })
            .collect();
        uses.extend(probed);
        Some(uses)
    }
}
