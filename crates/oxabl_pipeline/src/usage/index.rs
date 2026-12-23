//! [`UsageIndex`]: the rows of every file of a workspace pass, grouped by
//! table, and the answers that read them.

use std::cmp::Ordering;
use std::path::{Path, PathBuf};
use std::sync::{Arc, OnceLock};

use oxabl_schema::{Schema, TableId, redundant_to};
use rustc_hash::{FxHashMap, FxHashSet};

use super::judge::LookupKeys;
use super::{AccessRow, Doubt, EffectRow, FileUsage, GapKind, NameHow, UsagePlace};

/// The event of one row that the index reads: a row walked in the build, a use
/// compared in an abbreviation check. A guard counts it to see that the work
/// grows with the rows and not with the rows times the tables.
pub const ROW_STEP: &str = "usage.row";

/// Count one row read.
pub(super) fn count_row() {
    oxabl_common::test_tally::count(ROW_STEP);
}

/// Walk the rows of `list`, counting each one.
pub(super) fn rows<T>(list: &[T]) -> impl Iterator<Item = (usize, &T)> {
    list.iter().enumerate().inspect(|_| count_row())
}

/// The event of one gap that is made into a search of any index. A guard counts
/// it to see that the list is made once for an index and not for each table.
pub const GAP_STEP: &str = "usage.gap_search";

/// The event of one known or unknown search that is made into a
/// [`SearchUsage`], with its path and unit label.
pub const SEARCH_STEP: &str = "usage.search_row";

/// Searches each list of an [`IndexUsage`] holds at most.
pub const MAX_SEARCHES: usize = 2000;

/// Gaps a table answer lists at most.
pub const MAX_GAPS: usize = 1000;

/// The most places that [`UsageIndex::table_name_places`] gives.
pub const MAX_NAME_PLACES: usize = 1_000_000;

/// A span in a file, as a client shows it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlaceUsage {
    pub path: PathBuf,
    pub start: u32,
    pub end: u32,
    /// The path is an include file of the root, not the root itself.
    pub include: bool,
}

/// How a search found its records.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AccessUsage {
    /// `index`, `table-scan`, `rowid` or `unknown`.
    pub kind: &'static str,
    pub index: Option<String>,
    /// Why the model chose the index.
    pub reason: Option<&'static str>,
    pub tie: Option<&'static str>,
    pub whole: bool,
    /// Why the model names no index.
    pub unknown: Option<&'static str>,
}

/// The fields of a statement's own buffer, by name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FieldSetUsage {
    pub read: Vec<String>,
    pub written: Vec<String>,
    pub all_read: bool,
    pub all_written: bool,
    /// The fields an `EXCEPT` list leaves out of `all_written`.
    pub except: Vec<String>,
}

/// One effect of a statement on the table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EffectUsage {
    pub operation: &'static str,
    pub lock: Option<&'static str>,
    pub read: Option<&'static str>,
    pub shape: String,
    pub access: Option<AccessUsage>,
    pub fields: Option<FieldSetUsage>,
    pub place: PlaceUsage,
    /// How the statement names the table; `None` with one database.
    pub how: Option<&'static str>,
    /// The written table name is a proper prefix, with two or more databases.
    pub abbreviated: bool,
    /// A database with no schema file could hold the name.
    pub no_file: bool,
    /// The name is not known to mean this table.
    pub not_certain: bool,
}

/// The uses of names that are not sure, for an answer about one table. Both
/// counts are zero with one database.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct DoubtCounts {
    /// Names that a database with no file could hold: those that may mean the
    /// table, and those of the workspace that no table answers.
    pub no_file: usize,
    /// Names that may mean the table because of the bound buffers.
    pub not_certain: usize,
}

/// The effects of one unit of one root file on a table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnitUsage {
    pub root: PathBuf,
    /// `main`, `procedure Recalc`.
    pub unit: String,
    pub effects: Vec<EffectUsage>,
}

/// Something the rows cannot show: a unit or a file that can touch any table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UsageGap {
    pub root: PathBuf,
    pub unit: Option<String>,
    /// The kebab-case [`GapKind`], or the words of a standing gap.
    pub reason: String,
    pub place: Option<PlaceUsage>,
}

/// The part of a list an answer carries: `limit` rows from the `offset`-th.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Window {
    pub offset: usize,
    pub limit: usize,
}

/// A page of a list: the rows of the page, and how many there are in all.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Page<T> {
    pub rows: Vec<T>,
    pub total: usize,
}

/// What a workspace does to one table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TableUsage {
    /// The schema's spelling of the table name.
    pub table: String,
    pub units: Page<UnitUsage>,
    pub gaps: Page<UsageGap>,
    pub doubts: DoubtCounts,
}

/// One reference to a field, or one statement that covers it as part of a
/// record.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FieldUseRow {
    pub root: PathBuf,
    pub unit: String,
    pub place: PlaceUsage,
    pub write: bool,
    pub abbreviated: bool,
    /// The name as written; empty for a whole-record statement.
    pub written: String,
    pub whole_record: bool,
}

/// What a workspace does to one field.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FieldUsage {
    pub table: String,
    pub field: String,
    pub rows: Page<FieldUseRow>,
    /// How many of the rows name the field. The others are statements that
    /// cover it as part of a record (`BUFFER-COPY`, `EXPORT`).
    pub named: usize,
    /// What the rows cannot show, one line for each kind.
    pub gaps: Vec<String>,
    pub doubts: DoubtCounts,
}

/// One search of a table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SearchUsage {
    pub root: PathBuf,
    pub unit: String,
    pub place: PlaceUsage,
    pub access: AccessUsage,
}

/// What the searches of a workspace do to one index.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexRow {
    pub name: String,
    pub unique: bool,
    pub primary: bool,
    pub active: bool,
    pub word: bool,
    /// Known searches that chose it.
    pub searches: u32,
    /// Of those, searches that read the whole index.
    pub whole: u32,
    /// No known search chose it, and no search of the table has an index that
    /// the model cannot name, and no gap of the pass can hold a search. False
    /// for an index no search can choose (an inactive or a word index).
    pub unused: bool,
    /// No known search chose it, but an unknown search or a gap can have: its
    /// use is not known, and it is not known to be unused.
    pub use_unknown: bool,
    pub redundant_to: Option<String>,
}

/// What the searches of a workspace do to the indexes of one table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexUsage {
    pub table: String,
    pub indexes: Vec<IndexRow>,
    /// Known searches, at most [`MAX_SEARCHES`].
    pub searches: Vec<SearchUsage>,
    /// Searches of this table whose index the model cannot name, at most
    /// [`MAX_SEARCHES`].
    pub unknown: Vec<SearchUsage>,
    /// The gaps of the workspace that can hold a search of any index, at most
    /// [`MAX_SEARCHES`]. The list is the same for every table of the index.
    pub gaps: Arc<Vec<SearchUsage>>,
    /// A list was cut at [`MAX_SEARCHES`].
    pub truncated: bool,
    /// Searches whose access is known: the total.
    pub known_searches: usize,
    pub doubts: DoubtCounts,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct RowRef {
    pub part: u32,
    pub row: u32,
}

/// What the searches of a workspace say about one index of a table, for a
/// rule that asks whether it is chosen.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct IndexChoice {
    /// Known searches that chose the index.
    pub searches: u32,
    /// A search of the table whose index the model cannot name, or a gap of
    /// the pass, can have chosen it: no count says that it is not.
    pub undecided: bool,
}

/// The gaps of the pass that can hold a search of any index.
#[derive(Debug)]
struct GapSearches {
    rows: Arc<Vec<SearchUsage>>,
    truncated: bool,
}

/// How many units of the pass use a table or a field.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct UsageCounts {
    /// Units that use it.
    pub units: u32,
    /// Of those, units that read it.
    pub read: u32,
    /// Of those, units that write it.
    pub write: u32,
}

/// The rows of one table.
#[derive(Debug, Default)]
pub(super) struct TableSlot {
    pub effects: Vec<RowRef>,
    pub fields: Vec<RowRef>,
    pub records: Vec<RowRef>,
    pub tables: Vec<RowRef>,
    pub names: Vec<RowRef>,
    /// The doubtful names that may mean the table.
    pub doubts: Vec<RowRef>,
    /// The units that have an effect on the table or name one of its fields.
    pub counts: UsageCounts,
    /// The units that name each field of the table (by position), counted
    /// once for the pass. A statement that covers a field as part of a record
    /// is not counted here: [`UsageIndex::field_counts`] adds it.
    pub field_counts: FxHashMap<u16, UsageCounts>,
}

/// The units of one file that a count has seen: a count never reads the rows
/// of a table again.
#[derive(Default)]
struct SeenUnits {
    any: FxHashSet<(TableId, Option<u16>, u32)>,
    read: FxHashSet<(TableId, Option<u16>, u32)>,
    write: FxHashSet<(TableId, Option<u16>, u32)>,
}

impl SeenUnits {
    /// Count `unit` as a unit that names `table`, with no read and no write.
    fn name(&mut self, counts: &mut UsageCounts, key: (TableId, Option<u16>, u32)) {
        counts.units += u32::from(self.any.insert(key));
    }

    /// Count the use of `table` (and `field`) by `unit` in `counts`.
    fn count(&mut self, counts: &mut UsageCounts, key: (TableId, Option<u16>, u32), write: bool) {
        counts.units += u32::from(self.any.insert(key));
        if write {
            counts.write += u32::from(self.write.insert(key));
        } else {
            counts.read += u32::from(self.read.insert(key));
        }
    }
}

/// The [`EffectUsage::operation`] of a name of a table that no statement on
/// its records holds: a data source, a parameter buffer, `LIKE`.
pub const NAMES_OPERATION: &str = "names";

/// The rows of one unit of one part that use one table.
struct UnitGroup {
    part: u32,
    unit: u32,
    effects: Vec<RowRef>,
    names: Vec<RowRef>,
    /// Rows of [`FileUsage::doubts`] that are candidates.
    candidates: Vec<RowRef>,
}

impl UnitGroup {
    fn new(part: u32, unit: u32) -> UnitGroup {
        UnitGroup {
            part,
            unit,
            effects: Vec::new(),
            names: Vec::new(),
            candidates: Vec::new(),
        }
    }
}

/// The rows of every file of one workspace pass, grouped by table. Built once
/// for each pass; every answer reads the rows of one table.
#[derive(Debug)]
pub struct UsageIndex {
    pub(super) parts: Vec<Arc<FileUsage>>,
    pub(super) slots: FxHashMap<TableId, TableSlot>,
    /// Every gap of every part: it can touch any table.
    unknowns: Vec<RowRef>,
    /// Files the pass could not analyse, with the reason.
    unanalysed: Vec<(PathBuf, String)>,
    /// The doubtful names of the workspace that no table answers.
    tableless_no_file: usize,
    /// The table-name rows by the text that was written, folded: made on the
    /// first check of a new table name, so that the names of one document cost
    /// one walk over the rows and a lookup each.
    pub(super) table_words: OnceLock<FxHashMap<Box<str>, Vec<RowRef>>>,
    /// The lookup rows by what they asked, made on the first check of a
    /// changed name with two or more databases.
    pub(super) lookup_keys: OnceLock<LookupKeys>,
    /// The gaps as searches of any index, made on the first answer about an
    /// index: every table shares them.
    gap_searches: OnceLock<GapSearches>,
}

pub(super) fn at_u32(value: usize) -> u32 {
    u32::try_from(value).unwrap_or(u32::MAX)
}

impl UsageIndex {
    /// Group the rows of `parts`. `unanalysed` names the files that gave no
    /// part and why: each one is a gap of every table. One walk over every
    /// row.
    pub fn build(parts: Vec<Arc<FileUsage>>, unanalysed: Vec<(PathBuf, String)>) -> UsageIndex {
        let mut slots: FxHashMap<TableId, TableSlot> = FxHashMap::default();
        let mut unknowns = Vec::new();
        let mut tableless_no_file = 0;
        for (part_at, part) in parts.iter().enumerate() {
            let part_id = at_u32(part_at);
            let at_row = |row: usize| RowRef {
                part: part_id,
                row: at_u32(row),
            };
            // Each file counts its own units: the sets start empty.
            let mut seen = SeenUnits::default();
            for (at, row) in rows(&part.effects) {
                let slot = slots.entry(row.table).or_default();
                slot.effects.push(at_row(at));
                seen.count(
                    &mut slot.counts,
                    (row.table, None, row.unit),
                    row.op.writes(),
                );
            }
            for (at, row) in rows(&part.fields) {
                let slot = slots.entry(row.table).or_default();
                slot.fields.push(at_row(at));
                // A unit that names a field of the table uses the table, also
                // when it has no statement of its own on it (a parameter buffer).
                seen.count(&mut slot.counts, (row.table, None, row.unit), row.write);
                let counts = slot.field_counts.entry(row.field).or_default();
                seen.count(counts, (row.table, Some(row.field), row.unit), row.write);
            }
            for (at, row) in rows(&part.records) {
                slots.entry(row.table).or_default().records.push(at_row(at));
            }
            for (at, row) in rows(&part.tables) {
                let slot = slots.entry(row.table).or_default();
                slot.tables.push(at_row(at));
                seen.name(&mut slot.counts, (row.table, None, row.unit));
            }
            for (at, row) in rows(&part.names) {
                slots.entry(row.table).or_default().names.push(at_row(at));
            }
            for (at, _) in rows(&part.unknowns) {
                unknowns.push(at_row(at));
            }
            for (at, row) in rows(&part.doubts) {
                match row.table {
                    Some(table) => slots.entry(table).or_default().doubts.push(at_row(at)),
                    None => tableless_no_file += 1,
                }
            }
        }
        UsageIndex {
            parts,
            slots,
            unknowns,
            unanalysed,
            tableless_no_file,
            table_words: OnceLock::new(),
            lookup_keys: OnceLock::new(),
            gap_searches: OnceLock::new(),
        }
    }

    /// How many units use `table`: the units that have an effect on it, name it
    /// or name one of its fields. Zero for a table no unit uses.
    pub fn table_counts(&self, table: TableId) -> UsageCounts {
        self.slots
            .get(&table)
            .map(|slot| slot.counts)
            .unwrap_or_default()
    }

    /// How many units use the field at position `field` of `table`: the units
    /// that name it, and the units with a statement that covers it as part of a
    /// record (`BUFFER-COPY`, `EXPORT`), the same statements that
    /// [`UsageIndex::field_usage`] lists. A unit counts once.
    pub fn field_counts(&self, table: TableId, field: usize) -> UsageCounts {
        let Ok(field) = u16::try_from(field) else {
            return UsageCounts::default();
        };
        let Some(slot) = self.slots.get(&table) else {
            return UsageCounts::default();
        };
        let named = slot.field_counts.get(&field).copied().unwrap_or_default();
        let covers = |at: &&RowRef| self.part(**at).records[at.row as usize].covers(field);
        if !slot.records.iter().any(|at| covers(&at)) {
            return named;
        }
        // A record statement covers it: count the units of both lists again, so
        // that a unit with a field row and a record statement is one unit. The
        // walk reads the rows of this table, and only for a field that a record
        // statement covers.
        let mut counts = UsageCounts::default();
        let mut any: FxHashSet<(u32, u32)> = FxHashSet::default();
        let mut read: FxHashSet<(u32, u32)> = FxHashSet::default();
        let mut write: FxHashSet<(u32, u32)> = FxHashSet::default();
        let mut count = |counts: &mut UsageCounts, key: (u32, u32), writes: bool| {
            counts.units += u32::from(any.insert(key));
            if writes {
                counts.write += u32::from(write.insert(key));
            } else {
                counts.read += u32::from(read.insert(key));
            }
        };
        for at in &slot.fields {
            let row = &self.part(*at).fields[at.row as usize];
            if row.field == field {
                count(&mut counts, (at.part, row.unit), row.write);
            }
        }
        for at in slot.records.iter().filter(covers) {
            let row = &self.part(*at).records[at.row as usize];
            count(&mut counts, (at.part, row.unit), row.kind.writes());
        }
        counts
    }

    /// The counts of the doubtful names for an answer about `table`.
    pub fn doubt_counts(&self, table: TableId) -> DoubtCounts {
        let mut counts = DoubtCounts {
            no_file: self.tableless_no_file,
            not_certain: 0,
        };
        let rows = self.slots.get(&table).map_or(&[][..], |slot| &slot.doubts);
        for at in rows {
            match self.part(*at).doubts[at.row as usize].doubt {
                Doubt::NoFile => counts.no_file += 1,
                Doubt::NotCertain => counts.not_certain += 1,
            }
        }
        counts
    }

    /// The files whose rows the index holds.
    pub fn parts(&self) -> &[Arc<FileUsage>] {
        &self.parts
    }

    /// The rows of every list, for the memory estimate.
    pub fn row_count(&self) -> usize {
        self.parts.iter().map(|part| part.row_count()).sum()
    }

    /// Whether a part has a gap or a file was not analysed.
    pub fn has_gaps(&self) -> bool {
        !self.unknowns.is_empty() || !self.unanalysed.is_empty()
    }

    /// The files that gave no rows.
    pub fn unanalysed_count(&self) -> usize {
        self.unanalysed.len()
    }

    /// The files that gave no rows.
    pub fn unanalysed_files(&self) -> impl Iterator<Item = &Path> {
        self.unanalysed.iter().map(|(path, _)| path.as_path())
    }

    /// Whether a file was not analysed.
    pub fn has_unanalysed(&self) -> bool {
        !self.unanalysed.is_empty()
    }

    pub(super) fn part(&self, at: RowRef) -> &FileUsage {
        &self.parts[at.part as usize]
    }

    pub(super) fn root_of(&self, part: u32) -> &Path {
        self.parts[part as usize].root().unwrap_or(Path::new(""))
    }

    pub(super) fn place(&self, part: u32, place: UsagePlace) -> PlaceUsage {
        let file = self.parts[part as usize].files.get(usize::from(place.file));
        PlaceUsage {
            path: file.cloned().unwrap_or_default(),
            start: place.start,
            end: place.end,
            include: place.file != 0 && !place.is_none(),
        }
    }

    pub(super) fn unit_label(&self, part: u32, unit: u32) -> String {
        self.parts[part as usize]
            .units
            .get(unit as usize)
            .map(|row| row.label())
            .unwrap_or_default()
    }

    /// The gaps of the workspace, `limit` of them: each can touch any table.
    pub(super) fn gaps(&self, limit: usize) -> Page<UsageGap> {
        self.gap_page(limit, |_| true, true)
    }

    /// The dynamic accesses of the workspace, `limit` of them, and how many
    /// there are: a dynamic query or buffer, and a field named at run time.
    pub fn dynamic_gaps(&self, limit: usize) -> Page<UsageGap> {
        let dynamic = |kind| matches!(kind, GapKind::Dynamic | GapKind::DynamicField);
        self.gap_page(limit, dynamic, false)
    }

    /// The gaps that can hold a search of any index, `limit` of them: a field
    /// named at run time and a name with no place are left out.
    pub(super) fn search_gaps(&self, limit: usize) -> Page<UsageGap> {
        self.gap_page(limit, GapKind::can_hold_search, true)
    }

    /// The gaps of the kinds that `keep` takes, and the files that were not
    /// analysed when `unanalysed` is set. The total is whole; the rows are cut
    /// at `limit`.
    fn gap_page(
        &self,
        limit: usize,
        keep: impl Fn(GapKind) -> bool,
        unanalysed: bool,
    ) -> Page<UsageGap> {
        let mut rows: Vec<UsageGap> = Vec::new();
        let mut total = 0;
        for at in &self.unknowns {
            let row = &self.part(*at).unknowns[at.row as usize];
            if !keep(row.kind) {
                continue;
            }
            total += 1;
            if rows.len() >= limit {
                continue;
            }
            let unit = (row.unit != u32::MAX).then(|| self.unit_label(at.part, row.unit));
            rows.push(UsageGap {
                root: self.root_of(at.part).to_path_buf(),
                unit,
                reason: row.kind.as_str().to_string(),
                place: (!row.place.is_none()).then(|| self.place(at.part, row.place)),
            });
        }
        let unanalysed = if unanalysed {
            &self.unanalysed[..]
        } else {
            &[]
        };
        for (path, reason) in unanalysed.iter().take(limit.saturating_sub(rows.len())) {
            rows.push(UsageGap {
                root: path.clone(),
                unit: None,
                reason: format!("not analysed: {reason}"),
                place: None,
            });
        }
        rows.sort_by(|a, b| (&a.root, &a.reason).cmp(&(&b.root, &b.reason)));
        Page {
            rows,
            total: total + unanalysed.len(),
        }
    }

    /// The units that touch `table`, `limit` of them from the `offset`-th, in
    /// the order of their root path and position. `None` when the schema has
    /// no such table.
    pub fn table_usage(
        &self,
        schema: &Schema,
        table: TableId,
        window: Window,
    ) -> Option<TableUsage> {
        schema.get_by_id(table)?;
        let groups = self.unit_groups(table);
        let total = groups.len();
        let units = groups
            .iter()
            .skip(window.offset)
            .take(window.limit)
            .map(|group| UnitUsage {
                root: self.root_of(group.part).to_path_buf(),
                unit: self.unit_label(group.part, group.unit),
                effects: group
                    .effects
                    .iter()
                    .map(|row| self.effect_usage(schema, table, *row))
                    .chain(group.names.iter().map(|row| self.name_usage(*row)))
                    .chain(group.candidates.iter().map(|row| self.doubt_usage(*row)))
                    .collect(),
            })
            .collect();
        Some(TableUsage {
            table: schema.qualified_name(table).to_owned(),
            units: Page { rows: units, total },
            gaps: self.gaps(MAX_GAPS),
            doubts: self.doubt_counts(table),
        })
    }

    /// The units that use `table` with a statement or with its name, in the
    /// order of [`Self::compare_units`].
    fn unit_groups(&self, table: TableId) -> Vec<UnitGroup> {
        let Some(slot) = self.slots.get(&table) else {
            return Vec::new();
        };
        let place = |row: RowRef| self.part(row).effects[row.row as usize].place;
        let name_row = |row: RowRef| &self.part(row).tables[row.row as usize];
        let mut groups: Vec<UnitGroup> = Vec::new();
        let mut group_of: FxHashMap<(u32, u32), usize> = FxHashMap::default();
        // The effects of one unit are next to each other: a part lists them
        // unit by unit.
        for row in &slot.effects {
            let unit = self.part(*row).effects[row.row as usize].unit;
            match groups.last_mut() {
                Some(group) if group.part == row.part && group.unit == unit => {
                    group.effects.push(*row);
                }
                _ => {
                    group_of.insert((row.part, unit), groups.len());
                    let mut group = UnitGroup::new(row.part, unit);
                    group.effects.push(*row);
                    groups.push(group);
                }
            }
        }
        // The spans of the statements of each unit, by file and start, with the
        // furthest end so far: a name inside one is that statement's use.
        let spans: Vec<Vec<(u16, u32, u32)>> = groups
            .iter()
            .map(|group| {
                let mut spans: Vec<(u16, u32, u32)> = group
                    .effects
                    .iter()
                    .map(|row| place(*row))
                    .map(|p| (p.file, p.start, p.end))
                    .collect();
                spans.sort_unstable();
                for at in 1..spans.len() {
                    if spans[at - 1].0 == spans[at].0 {
                        spans[at].2 = spans[at].2.max(spans[at - 1].2);
                    }
                }
                spans
            })
            .collect();
        for row in &slot.tables {
            let name = name_row(*row);
            let key = (row.part, name.unit);
            if let Some(&at) = group_of.get(&key)
                && let Some(spans) = spans.get(at)
            {
                let next =
                    spans.partition_point(|s| (s.0, s.1) <= (name.place.file, name.place.start));
                let held = next.checked_sub(1).and_then(|at| spans.get(at));
                if matches!(held, Some(s) if s.0 == name.place.file && s.2 >= name.place.end) {
                    continue;
                }
            }
            let at = *group_of.entry(key).or_insert_with(|| {
                groups.push(UnitGroup::new(row.part, name.unit));
                groups.len() - 1
            });
            groups[at].names.push(*row);
        }
        self.group_candidates(slot, &mut groups, &mut group_of);
        for group in &mut groups {
            group.names.sort_by_key(|row| name_row(*row).place.start);
        }
        groups.sort_by(|a, b| self.compare_units((a.part, a.unit), (b.part, b.unit)));
        groups
    }

    /// Add the candidate rows of a table to the groups of their units.
    fn group_candidates(
        &self,
        slot: &TableSlot,
        groups: &mut Vec<UnitGroup>,
        group_of: &mut FxHashMap<(u32, u32), usize>,
    ) {
        for &row in &slot.doubts {
            let doubt = &self.part(row).doubts[row.row as usize];
            if !doubt.candidate {
                continue;
            }
            let at = *group_of.entry((row.part, doubt.unit)).or_insert_with(|| {
                groups.push(UnitGroup::new(row.part, doubt.unit));
                groups.len() - 1
            });
            groups[at].candidates.push(row);
        }
    }

    /// A name of the table that no statement on its records holds.
    fn name_usage(&self, at: RowRef) -> EffectUsage {
        let row = &self.part(at).tables[at.row as usize];
        EffectUsage {
            operation: NAMES_OPERATION,
            lock: None,
            read: None,
            shape: String::new(),
            access: None,
            fields: None,
            place: self.place(at.part, row.place),
            how: row.how.map(NameHow::as_str),
            abbreviated: row.how.is_some() && row.abbreviated,
            no_file: row.no_file,
            not_certain: false,
        }
    }

    /// A name that may mean the table.
    fn doubt_usage(&self, at: RowRef) -> EffectUsage {
        let row = &self.part(at).doubts[at.row as usize];
        EffectUsage {
            operation: NAMES_OPERATION,
            lock: None,
            read: None,
            shape: String::new(),
            access: None,
            fields: None,
            place: self.place(at.part, row.place),
            how: Some(row.how.as_str()),
            abbreviated: row.abbreviated,
            no_file: row.doubt == Doubt::NoFile,
            not_certain: row.doubt == Doubt::NotCertain,
        }
    }

    /// The order of two units: root path, then position of the unit.
    fn compare_units(&self, a: (u32, u32), b: (u32, u32)) -> Ordering {
        let start = |(part, unit): (u32, u32)| {
            self.parts[part as usize]
                .units
                .get(unit as usize)
                .map_or(0, |row| row.place.start)
        };
        self.root_of(a.0)
            .cmp(self.root_of(b.0))
            .then(a.0.cmp(&b.0))
            .then(start(a).cmp(&start(b)))
            .then(a.1.cmp(&b.1))
    }

    fn effect_usage(&self, schema: &Schema, table: TableId, at: RowRef) -> EffectUsage {
        let row = &self.part(at).effects[at.row as usize];
        EffectUsage {
            operation: row.op.as_str(),
            lock: row.lock,
            read: row.read.map(|kind| kind.as_str()),
            shape: row.shape.render(),
            access: row
                .access
                .map(|access| access_usage(schema, table, &access)),
            fields: field_set_usage(schema, table, row),
            place: self.place(at.part, row.place),
            how: row.how.map(NameHow::as_str),
            abbreviated: row.abbreviated,
            no_file: row.no_file,
            not_certain: false,
        }
    }

    /// Every reference to the field at position `field` of `table`, and every
    /// statement that covers it as part of a record, `limit` of them from the
    /// `offset`-th. `None` when the table or the field is not in the schema.
    pub fn field_usage(
        &self,
        schema: &Schema,
        (table, field): (TableId, usize),
        window: Window,
    ) -> Option<FieldUsage> {
        let def = schema.get_by_id(table)?;
        let field_def = def.fields.get(field)?;
        let field = u16::try_from(field).ok()?;
        let mut hits: Vec<(RowRef, bool)> = Vec::new();
        if let Some(slot) = self.slots.get(&table) {
            for at in &slot.fields {
                if self.part(*at).fields[at.row as usize].field == field {
                    hits.push((*at, false));
                }
            }
            for at in &slot.records {
                if self.part(*at).records[at.row as usize].covers(field) {
                    hits.push((*at, true));
                }
            }
        }
        hits.sort_by(|a, b| self.compare_hits(*a, *b));
        let total = hits.len();
        let named = hits.iter().filter(|(_, record)| !record).count();
        let rows = hits
            .iter()
            .skip(window.offset)
            .take(window.limit)
            .map(|&(at, record)| self.field_row(at, record, &field_def.display_name))
            .collect();
        Some(FieldUsage {
            table: schema.qualified_name(table).to_owned(),
            field: field_def.display_name.clone(),
            rows: Page { rows, total },
            named,
            gaps: self.gap_lines(),
            doubts: self.doubt_counts(table),
        })
    }

    /// The places that write the name of `table`, as the rows of the pass keep
    /// them: the buffer of a read, and the `FOR` of a `DEFINE BUFFER`. At most
    /// [`MAX_NAME_PLACES`] of them, in the order of the files.
    pub fn table_name_places(&self, table: TableId) -> Vec<PlaceUsage> {
        let Some(slot) = self.slots.get(&table) else {
            return Vec::new();
        };
        slot.tables
            .iter()
            .take(MAX_NAME_PLACES)
            .map(|at| self.place(at.part, self.part(*at).tables[at.row as usize].place))
            .collect()
    }

    /// The gaps of the workspace in words, one line for each kind of gap: the
    /// number of files and the first three. The work is one pass over the gaps
    /// and a sort, never a search of a list for each gap.
    fn gap_lines(&self) -> Vec<String> {
        let mut pairs: Vec<(GapKind, u32)> = self
            .unknowns
            .iter()
            .map(|at| (self.part(*at).unknowns[at.row as usize].kind, at.part))
            .collect();
        pairs.sort_unstable_by(|a, b| {
            a.0.cmp(&b.0)
                .then_with(|| self.root_of(a.1).cmp(self.root_of(b.1)))
        });
        pairs.dedup();
        let mut lines = Vec::new();
        let mut start = 0;
        while start < pairs.len() {
            let kind = pairs[start].0;
            let end = start + pairs[start..].iter().take_while(|p| p.0 == kind).count();
            let files: Vec<String> = pairs[start..end]
                .iter()
                .take(3)
                .map(|p| file_name(self.root_of(p.1)))
                .collect();
            lines.push(format!(
                "{} (in {} file(s), such as {})",
                gap_words(kind),
                end - start,
                files.join(", ")
            ));
            start = end;
        }
        if let Some((first, _)) = self.unanalysed.first() {
            lines.push(format!(
                "{} file(s) were not analysed, such as {}",
                self.unanalysed.len(),
                file_name(first)
            ));
        }
        lines
    }

    fn compare_hits(&self, a: (RowRef, bool), b: (RowRef, bool)) -> Ordering {
        let key = |(at, record): (RowRef, bool)| -> (u32, u32, u32) {
            let part = self.part(at);
            let (unit, place) = if record {
                let row = &part.records[at.row as usize];
                (row.unit, row.place)
            } else {
                let row = &part.fields[at.row as usize];
                (row.unit, row.place)
            };
            (unit, u32::from(place.file), place.start)
        };
        self.root_of(a.0.part)
            .cmp(self.root_of(b.0.part))
            .then(a.0.part.cmp(&b.0.part))
            .then(key(a).cmp(&key(b)))
    }

    fn field_row(&self, at: RowRef, record: bool, schema_name: &str) -> FieldUseRow {
        let part = self.part(at);
        if record {
            let row = &part.records[at.row as usize];
            return FieldUseRow {
                root: self.root_of(at.part).to_path_buf(),
                unit: self.unit_label(at.part, row.unit),
                place: self.place(at.part, row.place),
                write: row.kind.writes(),
                abbreviated: false,
                written: String::new(),
                whole_record: true,
            };
        }
        let row = &part.fields[at.row as usize];
        FieldUseRow {
            root: self.root_of(at.part).to_path_buf(),
            unit: self.unit_label(at.part, row.unit),
            place: self.place(at.part, row.place),
            write: row.write,
            abbreviated: row.abbreviated,
            written: part.written_field(at.row as usize, schema_name),
            whole_record: false,
        }
    }

    /// What the searches of the workspace do to each index of `table`.
    pub fn index_usage(&self, schema: &Schema, table: TableId) -> Option<IndexUsage> {
        self.index_usage_of(schema, table, false)
    }

    /// [`UsageIndex::index_usage`] with a row of `searches` for each search
    /// that reads a whole index only. The other known searches are counted
    /// (the counts of the indexes and `known_searches` are the same) and make
    /// no row, so a report that lists the whole-index searches pays no path
    /// and unit label for the rest.
    pub fn index_usage_whole(&self, schema: &Schema, table: TableId) -> Option<IndexUsage> {
        self.index_usage_of(schema, table, true)
    }

    fn index_usage_of(
        &self,
        schema: &Schema,
        table: TableId,
        whole_only: bool,
    ) -> Option<IndexUsage> {
        let def = schema.get_by_id(table)?;
        let mut counts = vec![(0u32, 0u32); def.indexes.len()];
        let mut searches = Vec::new();
        let mut unknown = Vec::new();
        let mut truncated = false;
        let mut known_searches = 0usize;
        for at in self.effect_rows(table) {
            let row = &self.part(*at).effects[at.row as usize];
            let Some(access) = &row.access else { continue };
            let list = match access {
                AccessRow::Index { index, whole, .. } => {
                    if let Some(count) = counts.get_mut(usize::from(*index)) {
                        count.0 += 1;
                        count.1 += u32::from(*whole);
                    }
                    known_searches += 1;
                    if whole_only && !*whole {
                        continue;
                    }
                    &mut searches
                }
                AccessRow::TableScan | AccessRow::Rowid => {
                    known_searches += 1;
                    if whole_only {
                        continue;
                    }
                    &mut searches
                }
                AccessRow::Unknown(_) => &mut unknown,
            };
            if list.len() >= MAX_SEARCHES {
                truncated = true;
                continue;
            }
            oxabl_common::test_tally::count(SEARCH_STEP);
            list.push(SearchUsage {
                root: self.root_of(at.part).to_path_buf(),
                unit: self.unit_label(at.part, row.unit),
                place: self.place(at.part, row.place),
                access: access_usage(schema, table, access),
            });
        }
        let gaps = self.gap_searches();
        for list in [&mut searches, &mut unknown] {
            sort_searches(list);
        }
        let undecided = !unknown.is_empty() || self.gaps_hold_a_search();
        Some(IndexUsage {
            table: schema.qualified_name(table).to_owned(),
            indexes: index_rows(def, &counts, undecided),
            searches,
            unknown,
            gaps: Arc::clone(&gaps.rows),
            truncated: truncated || gaps.truncated,
            known_searches,
            doubts: self.doubt_counts(table),
        })
    }

    /// Whether the searches of the workspace chose the index `index` of
    /// `table` (its name in any case), and whether they can say so at all. The
    /// work is the effect rows of the table: no search is made into a row of
    /// an answer. `None` when the table or the index is not in the schema.
    pub fn index_choice(
        &self,
        schema: &Schema,
        table: TableId,
        index: &str,
    ) -> Option<IndexChoice> {
        let def = schema.get_by_id(table)?;
        let wanted = def
            .indexes
            .iter()
            .position(|row| row.display_name.eq_ignore_ascii_case(index))?;
        let mut searches = 0u32;
        let mut unknown = false;
        for at in self.effect_rows(table) {
            match self.part(*at).effects[at.row as usize].access {
                Some(AccessRow::Index { index, .. }) if usize::from(index) == wanted => {
                    searches += 1;
                }
                Some(AccessRow::Unknown(_)) => unknown = true,
                _ => {}
            }
        }
        Some(IndexChoice {
            searches,
            undecided: unknown || self.gaps_hold_a_search(),
        })
    }

    fn effect_rows(&self, table: TableId) -> &[RowRef] {
        self.slots.get(&table).map_or(&[], |slot| &slot.effects)
    }

    /// Whether a gap or a file that was not analysed can hold a search of any
    /// index of any table.
    fn gaps_hold_a_search(&self) -> bool {
        !self.gap_searches().rows.is_empty() || !self.unanalysed.is_empty()
    }

    /// The gaps as searches of any index, made once for the index.
    fn gap_searches(&self) -> &GapSearches {
        self.gap_searches.get_or_init(|| self.make_gap_searches())
    }

    /// A gap that is no search (a field named at run time, a name with no
    /// place) is left out.
    fn make_gap_searches(&self) -> GapSearches {
        let mut rows = Vec::new();
        let mut truncated = false;
        for at in &self.unknowns {
            let row = &self.part(*at).unknowns[at.row as usize];
            if !row.kind.can_hold_search() {
                continue;
            }
            if rows.len() >= MAX_SEARCHES {
                truncated = true;
                break;
            }
            oxabl_common::test_tally::count(GAP_STEP);
            rows.push(self.gap_search(*at, row.kind, row.unit, row.place));
        }
        sort_searches(&mut rows);
        GapSearches {
            rows: Arc::new(rows),
            truncated,
        }
    }

    fn gap_search(&self, at: RowRef, kind: GapKind, unit: u32, place: UsagePlace) -> SearchUsage {
        let unit = if unit == u32::MAX {
            String::new()
        } else {
            self.unit_label(at.part, unit)
        };
        SearchUsage {
            root: self.root_of(at.part).to_path_buf(),
            unit,
            place: self.place(at.part, place),
            access: AccessUsage {
                kind: "unknown",
                index: None,
                reason: None,
                tie: None,
                whole: false,
                unknown: Some(kind.as_str()),
            },
        }
    }

    /// The tables that have an effect row, in the order of their ids.
    pub(super) fn tables_with_effects(&self) -> Vec<TableId> {
        let mut ids: Vec<TableId> = self
            .slots
            .iter()
            .filter(|(_, slot)| !slot.effects.is_empty())
            .map(|(id, _)| *id)
            .collect();
        ids.sort_by_key(|id| id.raw());
        ids
    }
}

fn sort_searches(list: &mut [SearchUsage]) {
    list.sort_by(|a, b| {
        (&a.root, &a.place.path, a.place.start).cmp(&(&b.root, &b.place.path, b.place.start))
    });
}

/// The rows of the indexes of `table` with the searches that chose each.
///
/// `undecided` says that a search that the model cannot place can have chosen
/// any of them: an index that no known search chose is then of unknown use.
fn index_rows(
    table: &oxabl_schema::Table,
    counts: &[(u32, u32)],
    undecided: bool,
) -> Vec<IndexRow> {
    table
        .indexes
        .iter()
        .zip(counts)
        .map(|(index, &(count, whole))| {
            let idle = count == 0 && !index.inactive && !index.word;
            IndexRow {
                name: index.display_name.clone(),
                unique: index.unique,
                primary: index.primary,
                active: !index.inactive,
                word: index.word,
                searches: count,
                whole,
                unused: idle && !undecided,
                use_unknown: idle && undecided,
                redundant_to: redundant_to(table, index)
                    .map(|(other, _)| other.display_name.clone()),
            }
        })
        .collect()
}

/// The name of a file, for a line of text.
fn file_name(path: &Path) -> String {
    path.file_name().map_or_else(
        || path.display().to_string(),
        |n| n.to_string_lossy().into_owned(),
    )
}

/// What a gap says to a person who asks about a field.
fn gap_words(kind: GapKind) -> &'static str {
    match kind {
        GapKind::Dynamic => "a dynamic query or buffer can name any table",
        GapKind::DynamicField => "a field is named at run time",
        GapKind::SkippedStatement => "a statement the parser skipped can name a table",
        GapKind::UnexpandedInclude => "an include did not expand",
        GapKind::RecoveredParse => "the parse recovered from an error",
        GapKind::TooComplex => "the file is past the analysis limit",
        GapKind::UnknownTable => {
            "a table name the analysis could not place can be a table of the schema"
        }
        GapKind::AmbiguousTable => "a table name that two databases hold can be either table",
        GapKind::Unplaced => "a search comes from text no file writes",
        GapKind::UnplacedName => "a name comes from text no file writes",
        GapKind::Truncated => "the file has more uses than the index keeps",
    }
}

fn access_usage(schema: &Schema, table: TableId, access: &AccessRow) -> AccessUsage {
    let mut out = AccessUsage {
        kind: "unknown",
        index: None,
        reason: None,
        tie: None,
        whole: false,
        unknown: None,
    };
    match access {
        AccessRow::Index {
            index,
            reason,
            tie,
            whole,
        } => {
            out.kind = "index";
            out.index = schema
                .get_by_id(table)
                .and_then(|def| def.indexes.get(usize::from(*index)))
                .map(|found| found.display_name.clone());
            out.reason = Some(reason.as_str());
            out.tie = Some(tie.as_str());
            out.whole = *whole;
        }
        AccessRow::TableScan => out.kind = "table-scan",
        AccessRow::Rowid => out.kind = "rowid",
        AccessRow::Unknown(why) => out.unknown = Some(why.as_str()),
    }
    out
}

fn field_set_usage(schema: &Schema, table: TableId, row: &EffectRow) -> Option<FieldSetUsage> {
    let set = &row.fields;
    if set.read.is_empty() && set.written.is_empty() && !set.all_read && !set.all_written {
        return None;
    }
    let def = schema.get_by_id(table)?;
    let names = |positions: &[u16]| -> Vec<String> {
        positions
            .iter()
            .filter_map(|at| def.fields.get(usize::from(*at)))
            .map(|field| field.display_name.clone())
            .collect()
    };
    Some(FieldSetUsage {
        read: names(&set.read),
        written: names(&set.written),
        all_read: set.all_read,
        all_written: set.all_written,
        except: names(&set.except),
    })
}
