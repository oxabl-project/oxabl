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

use super::index::{PlaceUsage, RowRef, rows};
use super::{AccessRow, ConflictKind, NewName, PlaceLines, UsageCounts, UsageIndex};
use crate::ReverseGraph;
use crate::reverse::Subject;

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
fn exact_table(schema: &Schema, database: Option<&str>, name: &str) -> Option<TableId> {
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
        Some(self.object_places(found, matches!(wanted, Wanted::Table), limit))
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
            parts.extend(found.iter().map(|(at, _, _)| at.part));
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
                    found.push((*at, row.place, Held::Statement));
                }
            }
        }
        if table || matches!(wanted, Wanted::Field(_)) {
            for (_, at) in rows(&slot.fields) {
                let row = &self.part(*at).fields[at.row as usize];
                if table || row.field == position {
                    found.push((*at, row.place, Held::Field));
                }
            }
            for (_, at) in rows(&slot.records) {
                let row = &self.part(*at).records[at.row as usize];
                if table || row.covers(position) {
                    found.push((*at, row.place, Held::Statement));
                }
            }
        }
        if table {
            for (_, at) in rows(&slot.tables) {
                let place = self.part(*at).tables[at.row as usize].place;
                found.push((*at, place, Held::Name));
            }
        }
    }

    /// The distinct places of `found`, sorted by path and position; the first
    /// `limit` are made into [`PlaceUsage`]s.
    fn object_places(&self, found: Vec<FoundRow>, table: bool, limit: usize) -> ObjectUses {
        let mut placed: Vec<(&Path, u32, u32, RowRef, super::UsagePlace, Held)> = found
            .into_iter()
            .filter(|(_, place, _)| !place.is_none())
            .filter_map(|(at, place, held)| {
                let file = self.part(at).files.get(usize::from(place.file))?;
                Some((file.as_path(), place.start, place.end, at, place, held))
            })
            .collect();
        placed.sort_by(|a, b| (a.0, a.1, a.2).cmp(&(b.0, b.1, b.2)));
        if table {
            drop_around_names(&mut placed);
        }
        placed.dedup_by(|a, b| (a.0, a.1, a.2) == (b.0, b.1, b.2));
        ObjectUses {
            total: placed.len(),
            places: placed
                .iter()
                .take(limit)
                .map(|(_, _, _, at, place, _)| self.place(at.part, *place))
                .collect(),
        }
    }
}

/// A row that uses an object: where it is, and what its place covers.
type FoundRow = (RowRef, super::UsagePlace, Held);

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
fn drop_around_names(placed: &mut Vec<(&Path, u32, u32, RowRef, super::UsagePlace, Held)>) {
    // Names do not overlap, so their ends are in the order of their starts.
    let names: Vec<(&Path, u32, u32)> = placed
        .iter()
        .filter(|row| row.5 == Held::Name)
        .map(|row| (row.0, row.1, row.2))
        .collect();
    placed.retain(|&(path, start, end, _, _, held)| match held {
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
    /// The database that a name with no database is in: that of the `.df`
    /// document, with two or more databases.
    database: Option<&'a str>,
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
            database: None,
        }
    }

    /// Answer about the tables and sequences of `database` only.
    #[must_use]
    pub fn in_database(mut self, database: &'a str) -> Self {
        self.database = Some(database);
        self
    }

    /// `name` as [`UsageIndex::object_uses`] reads it: with the database of
    /// this adapter, when it has one and the schema has two or more.
    fn in_full<'n>(&self, name: &'n str) -> Cow<'n, str> {
        match self.database {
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
        table: &str,
        name: &str,
        field: bool,
        limit: usize,
    ) -> (Vec<String>, usize) {
        let new = if field {
            NewName {
                table: table.to_string(),
                field: Some(name.to_string()),
                sequence: false,
            }
        } else {
            NewName {
                table: name.to_string(),
                field: None,
                sequence: false,
            }
        };
        // `Unsure` is a use the compiler's answer is not known for: it is no
        // use that would break.
        let known: Vec<_> = self
            .index
            .abbreviation_conflicts(self.schema, &[new])
            .into_iter()
            .filter(|conflict| conflict.kind != ConflictKind::Unsure)
            .collect();
        let shown = known
            .iter()
            .take(limit)
            .map(|conflict| self.place(&conflict.place.path, conflict.place.start))
            .collect();
        (shown, known.len())
    }

    fn object_uses(&self, object: &SchemaObject<'_>, limit: usize) -> Option<(Vec<String>, usize)> {
        if let SchemaObject::Sequence(name) = object {
            return self.sequence_uses(name, limit);
        }
        let table;
        let object = match *object {
            SchemaObject::Table(name) => {
                table = self.in_full(name);
                SchemaObject::Table(&table)
            }
            SchemaObject::Field { table: of, name } => {
                table = self.in_full(of);
                SchemaObject::Field {
                    table: &table,
                    name,
                }
            }
            SchemaObject::Index { table: of, name } => {
                table = self.in_full(of);
                SchemaObject::Index {
                    table: &table,
                    name,
                }
            }
            SchemaObject::Sequence(name) => SchemaObject::Sequence(name),
        };
        let mut found = self.index.object_uses(self.schema, &object, usize::MAX)?;
        // A place is shown as `path:line`, so two names on one line are one
        // place. With no line, the two cannot be told apart and both count.
        found.places.dedup_by(|a, b| {
            let line = |at: &PlaceUsage| self.lines.line(&at.path, at.start);
            a.path == b.path && line(a).is_some() && line(a) == line(b)
        });
        let shown = found
            .places
            .iter()
            .take(limit)
            .map(|place| self.place(&place.path, place.start))
            .collect();
        Some((shown, found.places.len()))
    }

    fn index_chosen(&self, table: &str, index: &str) -> Option<bool> {
        let id = exact_table(self.schema, self.database, table)?;
        let choice = self.index.index_choice(self.schema, id, index)?;
        if choice.searches > 0 {
            return Some(true);
        }
        // A search that oxabl cannot place can choose any index: only a pass
        // with nothing of the kind can say that no search does.
        (!choice.undecided).then_some(false)
    }
}

impl UsageUses<'_> {
    /// The files that name the sequence, from the graph's edges of that name.
    /// The files that call `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE` can
    /// read any sequence and are not counted. `None` with no graph, and for a
    /// sequence the pass's schema does not have: the edge exists only for a
    /// name the schema resolved.
    fn sequence_uses(&self, name: &str, limit: usize) -> Option<(Vec<String>, usize)> {
        let graph = self.graph?;
        let (scope, plain) = scoped(self.schema, self.database, name)?;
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
        let shown = edges
            .iter()
            .take(limit)
            .map(|(path, start)| match start {
                Some(start) => self.place(path, *start),
                None => path
                    .strip_prefix(self.root)
                    .unwrap_or(path)
                    .display()
                    .to_string(),
            })
            .collect();
        Some((shown, edges.len()))
    }
}
