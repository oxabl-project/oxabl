//! What a client shows beside a table, a field or an index of the schema: the
//! counts of a hover ([`usage_line`]) and the answers that the `.df` rules ask
//! for ([`UsageUses`], an adapter for [`SchemaUses`]).
//!
//! Both read the last workspace pass and never start one.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_lint::{SchemaObject, SchemaUses};
use oxabl_schema::{Schema, fold_atom};

use super::index::{PlaceUsage, RowRef, rows};
use super::{AccessRow, ConflictKind, NewName, PlaceLines, UsageCounts, UsageIndex};
use crate::ReverseGraph;
use crate::reverse::Subject;

/// The line a hover adds about the table `table`, or about its field `field`
/// when it is given, from the last workspace pass `index` made with `schema`:
/// `Used in 2 units: 1 read, 1 write (last workspace pass)`. A name that is
/// not in the schema, exactly as written, gives no line. A name that no unit
/// uses says so, and says why that is no proof: a file the pass could not
/// read, or code that it cannot analyse (a dynamic query).
#[must_use]
pub fn usage_line(
    index: &UsageIndex,
    schema: &Schema,
    table: &str,
    field: Option<&str>,
) -> Option<String> {
    // The names are exact: the title of a hover holds the full name, and a
    // `.df` document can add a name that is the start of one of the pass.
    let id = schema.table_id(&fold_atom(table))?;
    let def = schema.get_by_id(id)?;
    let counts = match field {
        None => index.table_counts(id),
        Some(name) => {
            let found = def.field(name)?;
            let at = def.fields.iter().position(|f| std::ptr::eq(f, found))?;
            index.field_counts(id, at)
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
    if let Some(line) = usage_line(index, schema, &table, field.as_deref()) {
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
    /// The places that use `object`, read from the rows of its table only.
    ///
    /// - A table: a statement on it, a field of it, a statement on a record of
    ///   it and a table name that stands for it.
    /// - A field: a reference to it, and a statement that covers it as part of
    ///   a record (`BUFFER-COPY`, `EXPORT`).
    /// - An index: a search that chooses it, `USE-INDEX` included.
    ///
    /// A place is one `(file, start, end)`: a use in an include that two roots
    /// expand is one place. A use in text that no file wrote has no place and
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
        let id = schema.table_id(&fold_atom(table))?;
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
        let mut found: Vec<(RowRef, super::UsagePlace)> = Vec::new();
        if let Some(slot) = self.slots.get(&id) {
            self.collect_object_rows(slot, (wanted, position), &mut found);
        }
        Some(self.object_places(found, limit))
    }

    /// The roots with a row that uses the field `table.field`: a reference to
    /// it, or a statement that covers it as part of a record. In the order of
    /// the paths, each once. `None` when the schema has no such field.
    pub fn field_roots(&self, schema: &Schema, table: &str, field: &str) -> Option<Vec<PathBuf>> {
        let id = schema.table_id(&fold_atom(table))?;
        let def = schema.get_by_id(id)?;
        let found = def.field(field)?;
        let position = def.fields.iter().position(|f| std::ptr::eq(f, found))?;
        let position = u16::try_from(position).ok()?;
        let mut parts: Vec<u32> = Vec::new();
        if let Some(slot) = self.slots.get(&id) {
            let mut found: Vec<(RowRef, super::UsagePlace)> = Vec::new();
            self.collect_object_rows(slot, (Wanted::Field(field), position), &mut found);
            parts.extend(found.iter().map(|(at, _)| at.part));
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
        found: &mut Vec<(RowRef, super::UsagePlace)>,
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
                    found.push((*at, row.place));
                }
            }
        }
        if table || matches!(wanted, Wanted::Field(_)) {
            for (_, at) in rows(&slot.fields) {
                let row = &self.part(*at).fields[at.row as usize];
                if table || row.field == position {
                    found.push((*at, row.place));
                }
            }
            for (_, at) in rows(&slot.records) {
                let row = &self.part(*at).records[at.row as usize];
                if table || row.covers(position) {
                    found.push((*at, row.place));
                }
            }
        }
        if table {
            for (_, at) in rows(&slot.tables) {
                found.push((*at, self.part(*at).tables[at.row as usize].place));
            }
        }
    }

    /// The distinct places of `found`, sorted by path and position; the first
    /// `limit` are made into [`PlaceUsage`]s.
    fn object_places(&self, found: Vec<(RowRef, super::UsagePlace)>, limit: usize) -> ObjectUses {
        let mut placed: Vec<(&Path, u32, u32, RowRef, super::UsagePlace)> = found
            .into_iter()
            .filter(|(_, place)| !place.is_none())
            .filter_map(|(at, place)| {
                let file = self.part(at).files.get(usize::from(place.file))?;
                Some((file.as_path(), place.start, place.end, at, place))
            })
            .collect();
        placed.sort_by(|a, b| (a.0, a.1, a.2).cmp(&(b.0, b.1, b.2)));
        placed.dedup_by(|a, b| (a.0, a.1, a.2) == (b.0, b.1, b.2));
        ObjectUses {
            total: placed.len(),
            places: placed
                .iter()
                .take(limit)
                .map(|(_, _, _, at, place)| self.place(at.part, *place))
                .collect(),
        }
    }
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
            }
        } else {
            NewName {
                table: name.to_string(),
                field: None,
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
        let found = self.index.object_uses(self.schema, object, limit)?;
        let shown = found
            .places
            .iter()
            .map(|place| self.place(&place.path, place.start))
            .collect();
        Some((shown, found.total))
    }

    fn index_chosen(&self, table: &str, index: &str) -> Option<bool> {
        let id = self.schema.table_id(&fold_atom(table))?;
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
        self.schema.sequence(name)?;
        let found = graph.dependents(&Subject::sequence(name));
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
