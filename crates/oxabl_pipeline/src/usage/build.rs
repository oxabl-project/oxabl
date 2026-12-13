//! [`FileUsage::of`]: the rows of one file, from its effects and its
//! expansion.

use std::path::{Path, PathBuf};

use oxabl_analyze::ExpandedFile;
use oxabl_ast::Span;
use oxabl_effects::{
    Access, Effect, EffectUnknown, FieldAccess, FieldList, FieldSet, FileEffects, IndexChoice,
};
use oxabl_index::search::normalize_lexically;
use oxabl_schema::{Schema, TableId, fold_atom};
use oxabl_scope::{Lock, Table};
use rustc_hash::FxHashMap;

use super::{
    AccessRow, EffectRow, FieldListRow, FieldRow, FieldSetRow, FileUsage, GapKind, JoinRow,
    MAX_FILES_PER_ROOT, MAX_ROWS_PER_FILE, RecordRow, Spelling, TableNameRow, UnitRow, UnknownRow,
    UsagePlace, row_id,
};

impl FileUsage {
    /// The rows of the file at `root`, from `effects` (made over the expansion
    /// of the file's text) and `expanded`, which places each span in the file
    /// that wrote it. An include whose text is missing from the expansion makes
    /// a gap of the file: the missing text can use any table. A parse that
    /// recovered from an error is the same, and the caller who knows it says
    /// so with [`FileUsage::note_recovered_parse`].
    pub fn of(
        root: &Path,
        expanded: &ExpandedFile,
        effects: &FileEffects,
        schema: &Schema,
    ) -> FileUsage {
        let out = FileUsage {
            files: vec![root.to_path_buf()],
            ..FileUsage::default()
        };
        let mut builder = Builder {
            expanded,
            schema,
            out,
            file_ids: FxHashMap::default(),
            tables: FxHashMap::default(),
            maps: FxHashMap::default(),
        };
        builder.units(effects);
        builder.file_gaps();
        builder.fields(effects);
        builder.records(effects);
        builder.table_names(effects);
        builder.out
    }

    /// The rows of a file whose parse recovered from an error: the text the
    /// parser skipped can use any table, so the file is a gap.
    pub fn note_recovered_parse(&mut self) {
        self.add_file_gap(GapKind::RecoveredParse);
    }

    /// A gap of the file, once for each kind. A unit that already carries the
    /// same gap (the effects give it to a unit that holds the missing text)
    /// makes no second row.
    fn add_file_gap(&mut self, kind: GapKind) {
        if self.unknowns.iter().any(|row| row.kind == kind) {
            return;
        }
        self.unknowns.push(UnknownRow {
            unit: u32::MAX,
            kind,
            place: UsagePlace::NONE,
        });
    }
}

/// The positions of the fields and indexes of one table, by the schema's own
/// spelling.
struct TableMaps<'s> {
    fields: FxHashMap<&'s str, u16>,
    indexes: FxHashMap<&'s str, u16>,
}

struct Builder<'a> {
    expanded: &'a ExpandedFile,
    schema: &'a Schema,
    out: FileUsage,
    file_ids: FxHashMap<PathBuf, u16>,
    /// The id of each table name the effects use, resolved once.
    tables: FxHashMap<String, Option<TableId>>,
    maps: FxHashMap<TableId, TableMaps<'a>>,
}

impl<'a> Builder<'a> {
    /// The id of a database table, by its name as the effects give it. A
    /// temp-table, and a table the schema does not have, have none.
    fn table_id(&mut self, table: &Table) -> Option<TableId> {
        let Table::Database(name) = table else {
            return None;
        };
        self.named_table(name)
    }

    fn named_table(&mut self, name: &str) -> Option<TableId> {
        if let Some(known) = self.tables.get(name) {
            return *known;
        }
        let found = self.schema.resolve_table(&fold_atom(name));
        self.tables.insert(name.to_string(), found);
        found
    }

    fn maps(&mut self, id: TableId) -> Option<&TableMaps<'a>> {
        if !self.maps.contains_key(&id) {
            let table = self.schema.get_by_id(id)?;
            let positions = |names: Vec<&'a str>| -> FxHashMap<&'a str, u16> {
                names
                    .into_iter()
                    .enumerate()
                    .filter_map(|(at, name)| Some((name, u16::try_from(at).ok()?)))
                    .collect()
            };
            let maps = TableMaps {
                fields: positions(
                    table
                        .fields
                        .iter()
                        .map(|f| f.display_name.as_str())
                        .collect(),
                ),
                indexes: positions(
                    table
                        .indexes
                        .iter()
                        .map(|i| i.display_name.as_str())
                        .collect(),
                ),
            };
            self.maps.insert(id, maps);
        }
        self.maps.get(&id)
    }

    fn field_at(&mut self, id: TableId, name: &str) -> Option<u16> {
        self.maps(id)?.fields.get(name).copied()
    }

    fn fields_at(&mut self, id: TableId, names: &[String]) -> Box<[u16]> {
        names
            .iter()
            .filter_map(|name| self.field_at(id, name))
            .collect()
    }

    /// Whether another row fits.
    fn room(&mut self) -> bool {
        if self.out.row_count() < MAX_ROWS_PER_FILE {
            return true;
        }
        if !self.out.truncated {
            self.out.truncated = true;
            self.out.unknowns.push(UnknownRow {
                unit: u32::MAX,
                kind: GapKind::Truncated,
                place: UsagePlace::NONE,
            });
        }
        false
    }

    /// The place of a span of the expanded text, in the file that wrote it.
    fn place(&mut self, span: Span) -> Option<UsagePlace> {
        if let Some(root) = self.expanded.resolve_root_span(span) {
            return Some(UsagePlace {
                file: 0,
                start: root.start,
                end: root.end,
            });
        }
        let (path, found, _) = self.expanded.resolve_include_span(span)?;
        let path = normalize_lexically(path);
        let next = self.out.files.len();
        let file = match self.file_ids.get(&path) {
            Some(&file) => file,
            None if next < MAX_FILES_PER_ROOT => {
                let file = u16::try_from(next).ok()?;
                self.file_ids.insert(path.clone(), file);
                self.out.files.push(path);
                file
            }
            None => return None,
        };
        Some(UsagePlace {
            file,
            start: found.start,
            end: found.end,
        })
    }

    /// A place, or a gap of the unit when the text has none: `kind` is the gap
    /// of a row that is a search ([`GapKind::Unplaced`]) or a name
    /// ([`GapKind::UnplacedName`]).
    fn place_or_gap(&mut self, unit: u32, span: Span, kind: GapKind) -> Option<UsagePlace> {
        let place = self.place(span);
        if place.is_none() {
            self.out.unknowns.push(UnknownRow {
                unit,
                kind,
                place: UsagePlace::NONE,
            });
        }
        place
    }

    fn text(&self, span: Span) -> &str {
        self.expanded
            .text
            .get(span.start as usize..span.end as usize)
            .unwrap_or_default()
    }

    fn units(&mut self, effects: &FileEffects) {
        for unit in effects.units() {
            let place = self.place(unit.span).unwrap_or(UsagePlace::NONE);
            let at = row_id(self.out.units.len());
            self.out.units.push(UnitRow {
                kind: unit.kind,
                name: unit.name.as_deref().map(Box::from),
                place,
                fields: (0, 0),
            });
            for (reason, span) in &unit.unknown {
                if let Some(kind) = gap_of(*reason) {
                    let place = self.place(*span).unwrap_or(UsagePlace::NONE);
                    self.out.unknowns.push(UnknownRow {
                        unit: at,
                        kind,
                        place,
                    });
                }
            }
            for effect in effects.unit_effects(unit.unit) {
                if !self.room() {
                    return;
                }
                self.effect(at, effect);
            }
        }
    }

    /// The gaps that belong to the file and to no unit. A unit that already
    /// carries the same gap (the effects give it to a unit that holds the
    /// missing text) makes no second row.
    fn file_gaps(&mut self) {
        if self.expanded.lost_include_text() {
            self.out.add_file_gap(GapKind::UnexpandedInclude);
        }
    }

    fn effect(&mut self, unit: u32, effect: &Effect) {
        let Some(table) = self.table_id(&effect.table) else {
            return;
        };
        let Some(place) = self.place_or_gap(unit, effect.statement, GapKind::Unplaced) else {
            return;
        };
        let fields = self.field_set(table, &effect.fields);
        let access = self.access(table, effect.access.as_ref());
        self.out.effects.push(EffectRow {
            unit,
            table,
            op: effect.op,
            lock: lock_label(effect.lock.as_ref()),
            read: effect.read,
            shape: effect.shape,
            access,
            fields,
            place,
        });
        let search = row_id(self.out.effects.len() - 1);
        self.joins(unit, search, table, effect);
    }

    fn field_set(&mut self, table: TableId, set: &FieldSet) -> FieldSetRow {
        FieldSetRow {
            read: self.fields_at(table, &set.read),
            written: self.fields_at(table, &set.written),
            all_read: set.all_read,
            all_written: set.all_written,
            except: self.fields_at(table, &set.except),
        }
    }

    fn access(&mut self, table: TableId, access: Option<&Access>) -> Option<AccessRow> {
        Some(match access? {
            Access::Index(choice) => self.index_access(table, choice),
            Access::TableScan => AccessRow::TableScan,
            Access::Rowid(_) => AccessRow::Rowid,
            Access::Unknown(reason) => AccessRow::Unknown(*reason),
        })
    }

    /// A search that chose an index the table does not have is unknown.
    fn index_access(&mut self, table: TableId, choice: &IndexChoice) -> AccessRow {
        let found = self
            .maps(table)
            .and_then(|maps| maps.indexes.get(choice.name.as_str()).copied());
        match found {
            Some(index) => AccessRow::Index {
                index,
                reason: choice.reason,
                tie: choice.tie,
                whole: choice.whole,
            },
            None => AccessRow::Unknown(oxabl_effects::IndexUnknown::UnknownIndex),
        }
    }

    fn joins(&mut self, unit: u32, search: u32, table: TableId, effect: &Effect) {
        for join in &effect.joins {
            let Some(other_table) = self.table_id(&join.other_table) else {
                continue;
            };
            let (Some(field), Some(other_field)) = (
                self.field_at(table, &join.field),
                self.field_at(other_table, &join.other_field),
            ) else {
                continue;
            };
            if !self.room() {
                return;
            }
            let Some(place) = self.place_or_gap(unit, join.at, GapKind::UnplacedName) else {
                continue;
            };
            self.out.joins.push(JoinRow {
                unit,
                search,
                table,
                field,
                other_table,
                other_field,
                op: join.op,
                kind: join.kind,
                conjunct: join.conjunct,
                place,
            });
        }
    }

    /// The field uses, grouped by unit with the order of the source kept
    /// within a unit.
    fn fields(&mut self, effects: &FileEffects) {
        let mut found: Vec<FieldRow> = Vec::new();
        let mut spellings: Vec<(u32, Box<str>)> = Vec::new();
        for field_use in effects.field_uses() {
            let unit = u32::try_from(field_use.unit.index()).unwrap_or(u32::MAX);
            // The table may be a record of an unread superclass: the unit
            // carries the gap, and the use is no known use of the schema table.
            if field_use.unread {
                continue;
            }
            let Some(table) = self.table_id(&field_use.table) else {
                continue;
            };
            let Some(field) = self.field_at(table, &field_use.field) else {
                continue;
            };
            if !self.room_for(found.len()) {
                break;
            }
            let Some(place) = self.place_or_gap(unit, field_use.at, GapKind::UnplacedName) else {
                continue;
            };
            let written = self.text(field_use.at);
            let qualified = place_text_before(self.expanded.text.as_bytes(), field_use.at) == b'.';
            let exact = written == field_use.field.get(..written.len()).unwrap_or_default();
            if !exact {
                spellings.push((row_id(found.len()), Box::from(written)));
            }
            found.push(FieldRow {
                unit,
                table,
                field,
                place,
                write: matches!(field_use.access, FieldAccess::Write(_)),
                abbreviated: field_use.abbreviated,
                qualified,
                written_len: u16::try_from(written.len()).unwrap_or(u16::MAX),
            });
        }
        self.group_fields(found, spellings);
    }

    /// Whether another row fits when `pending` rows are not yet counted.
    fn room_for(&mut self, pending: usize) -> bool {
        if self.out.row_count() + pending < MAX_ROWS_PER_FILE {
            return true;
        }
        if !self.out.truncated {
            self.out.truncated = true;
            self.out.unknowns.push(UnknownRow {
                unit: u32::MAX,
                kind: GapKind::Truncated,
                place: UsagePlace::NONE,
            });
        }
        false
    }

    /// Stable-sort the rows by unit, and point each unit at its rows and each
    /// spelling at its row's new position.
    fn group_fields(&mut self, found: Vec<FieldRow>, spellings: Vec<(u32, Box<str>)>) {
        let mut order: Vec<usize> = (0..found.len()).collect();
        order.sort_by_key(|&at| found[at].unit);
        let mut new_at = vec![0u32; found.len()];
        for (new, &old) in order.iter().enumerate() {
            new_at[old] = row_id(new);
            self.out.fields.push(found[old]);
        }
        for (old, text) in spellings {
            let new = new_at.get(old as usize).copied().unwrap_or(u32::MAX);
            self.out.spellings.push((Spelling::Field(new), text));
        }
        let mut start = 0usize;
        while start < self.out.fields.len() {
            let unit = self.out.fields[start].unit;
            let end = start
                + self.out.fields[start..]
                    .iter()
                    .take_while(|row| row.unit == unit)
                    .count();
            if let Some(row) = self.out.units.get_mut(unit as usize) {
                row.fields = (row_id(start), row_id(end));
            }
            start = end;
        }
        self.out.spellings.sort();
    }

    fn records(&mut self, effects: &FileEffects) {
        for record in effects.record_uses() {
            // The table may be a record of an unread superclass: the unit
            // carries the gap, and the statement is no known use.
            if record.unread {
                continue;
            }
            let unit = u32::try_from(record.unit.index()).unwrap_or(u32::MAX);
            let Some(table) = self.table_id(&record.table) else {
                continue;
            };
            if !self.room() {
                return;
            }
            let Some(place) = self.place_or_gap(unit, record.at, GapKind::UnplacedName) else {
                continue;
            };
            let list = match &record.fields {
                FieldList::All => FieldListRow::All,
                FieldList::Except(names) => FieldListRow::Except(self.fields_at(table, names)),
                FieldList::Only(names) => FieldListRow::Only(self.fields_at(table, names)),
            };
            self.out.records.push(RecordRow {
                unit,
                table,
                place,
                kind: record.kind,
                list,
            });
        }
    }

    fn table_names(&mut self, effects: &FileEffects) {
        for name in effects.table_name_uses() {
            let unit = u32::try_from(name.unit.index()).unwrap_or(u32::MAX);
            let Some(table) = self.named_table(&name.table) else {
                continue;
            };
            if !self.room() {
                return;
            }
            let Some(place) = self.place_or_gap(unit, name.at, GapKind::UnplacedName) else {
                continue;
            };
            let written: Box<str> = Box::from(self.text(name.at));
            let written_len = u16::try_from(written.len()).unwrap_or(u16::MAX);
            if *written != *name.table.get(..written.len()).unwrap_or_default() {
                let row = row_id(self.out.tables.len());
                self.out.spellings.push((Spelling::Table(row), written));
            }
            self.out.tables.push(TableNameRow {
                unit,
                table,
                place,
                abbreviated: name.abbreviated,
                written_len,
            });
        }
        self.out.spellings.sort();
    }
}

/// The byte before `span` in `text`, or 0 at the start.
fn place_text_before(text: &[u8], span: Span) -> u8 {
    (span.start as usize)
        .checked_sub(1)
        .and_then(|at| text.get(at))
        .copied()
        .unwrap_or(0)
}

/// The gap an unknown of the effects makes, or none for a reason that cannot
/// touch a table of the schema: no schema is loaded, so no table is named, or
/// the name is no table of the schema and no leading part of one.
fn gap_of(reason: EffectUnknown) -> Option<GapKind> {
    match reason {
        EffectUnknown::Dynamic => Some(GapKind::Dynamic),
        EffectUnknown::DynamicField => Some(GapKind::DynamicField),
        EffectUnknown::SkippedStatement => Some(GapKind::SkippedStatement),
        EffectUnknown::UnexpandedInclude => Some(GapKind::UnexpandedInclude),
        EffectUnknown::RecoveredParse => Some(GapKind::RecoveredParse),
        EffectUnknown::TooComplex => Some(GapKind::TooComplex),
        EffectUnknown::UnplacedTable => Some(GapKind::UnknownTable),
        EffectUnknown::UnknownTable | EffectUnknown::NoSchema => None,
    }
}

fn lock_label(lock: Option<&Lock>) -> Option<&'static str> {
    match lock? {
        Lock::Explicit(mode) => Some(mode.as_str()),
        Lock::Default => Some("share-lock(default)"),
        Lock::TempTable => None,
        Lock::Unknown(_) => Some("unknown"),
    }
}
