//! [`FileUsage::of`]: the rows of one file, from its effects and its
//! expansion.

use std::path::{Path, PathBuf};

use oxabl_analyze::ExpandedFile;
use oxabl_ast::Span;
use oxabl_effects::{
    Access, Effect, EffectUnknown, FieldAccess, FieldList, FieldSet, FileEffects, IndexChoice,
};
use oxabl_index::search::normalize_lexically;
use oxabl_schema::{
    Binding, KeyScope, LookupKey, LookupKind, NotKnownReason, Schema, SequenceId, TableId,
};
use oxabl_scope::{Lock, Table};
use oxabl_semantic::{Named, Semantic, SemanticLookup, SequenceResolution, TableResolution};
use rustc_hash::{FxHashMap, FxHashSet};

use super::{
    AccessRow, Answered, Doubt, DoubtRow, EffectRow, FieldListRow, FieldRow, FieldSetRow,
    FileUsage, GapKind, JoinRow, LookupRow, MAX_FILES_PER_ROOT, MAX_ROWS_PER_FILE, NameHow,
    NameRow, RecordRow, SchemaName, Spelling, TableNameRow, UnitRow, UnknownRow, UsagePlace,
    row_id,
};

impl FileUsage {
    /// The rows of the file at `root`, from `effects` (made over the expansion
    /// of the file's text), the written names of its `semantic` pass, which add
    /// the names that no effect reports, and `expanded`, which places
    /// each span in the file that wrote it. An include whose text is missing from the expansion makes
    /// a gap of the file: the missing text can use any table. A parse that
    /// recovered from an error is the same, and the caller who knows it says
    /// so with [`FileUsage::note_recovered_parse`].
    pub fn of(
        root: &Path,
        expanded: &ExpandedFile,
        effects: &FileEffects,
        schema: &Schema,
        semantic: Option<&Semantic>,
    ) -> FileUsage {
        let lookups = semantic.map_or(&[][..], |semantic| &semantic.lookups);
        let out = FileUsage {
            files: vec![root.to_path_buf()],
            ..FileUsage::default()
        };
        let mut builder = Builder {
            expanded,
            schema,
            out,
            file_ids: FxHashMap::default(),
            table_gaps: FxHashSet::default(),
            maps: FxHashMap::default(),
            names: Vec::new(),
        };
        if let Some(semantic) = semantic {
            builder.resolve_names(semantic);
        }
        // The one-database pass fills none of the side tables.
        let multi = semantic.filter(|_| schema.is_multi());
        // First, so that a gap takes the place of the first use in the source.
        builder.unanswered(effects);
        builder.units(effects);
        builder.file_gaps();
        builder.fields(effects, lookups);
        builder.records(effects);
        builder.table_names(effects, lookups);
        builder.name_rows(effects, lookups);
        builder.resolved_names(effects);
        if let Some(semantic) = multi {
            for at in 0..builder.names.len() {
                let name = builder.names[at];
                builder.table_lookups(effects, semantic, &name);
            }
            builder.other_lookups(effects, semantic);
        }
        builder.skipped_names(effects, lookups);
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

/// What a resolved table name is to the rows.
enum Answer {
    Table(TableId),
    Gap(GapKind),
    Nothing,
}

/// One name of the semantic pass of a schema of two or more databases.
#[derive(Clone, Copy)]
struct Name<'a> {
    /// The whole name, `t` or `db.t`.
    span: Span,
    /// The table part.
    part: Span,
    resolution: &'a TableResolution,
    key: &'a LookupKey,
    how: NameHow,
}

/// The gap of a name that is not known; none when no file of the layout can
/// change what it means.
fn not_known_gap(reason: NotKnownReason, no_candidate: bool) -> Option<GapKind> {
    match reason {
        NotKnownReason::NoFileQualifier => None,
        NotKnownReason::NoFile if no_candidate => None,
        NotKnownReason::NoFile
        | NotKnownReason::UnknownQualifier
        | NotKnownReason::Binding
        | NotKnownReason::Fragment
        | NotKnownReason::UnreadBase
        | NotKnownReason::MetaschemaAbbreviation
        | NotKnownReason::TooManyCandidates
        | NotKnownReason::FieldPositionAbbreviation
        | NotKnownReason::UnknownSequenceDatabase => Some(GapKind::UnknownTable),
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
    /// The gaps of a table with no one answer, one for each unit and kind.
    table_gaps: FxHashSet<(u32, GapKind)>,
    maps: FxHashMap<TableId, TableMaps<'a>>,
    /// Sorted by the span.
    names: Vec<Name<'a>>,
}

impl<'a> Builder<'a> {
    /// The id of a database table that `unit` uses at `at`; a temp-table and a
    /// table the schema does not have have none. A name with no one answer is
    /// a gap of the unit where it can hide a use.
    fn table_id(&mut self, unit: u32, at: Span, table: &Table) -> Option<TableId> {
        let kind = match table {
            Table::Database { id, .. } => return Some(*id),
            Table::Ambiguous { .. } => GapKind::AmbiguousTable,
            Table::NotKnown {
                reason, candidates, ..
            } => not_known_gap(*reason, candidates.is_empty())?,
            Table::TempTable { .. } | Table::Unknown(_) => return None,
        };
        self.table_gap(unit, at, kind);
        None
    }

    /// The gap of a table with no one answer, once for each unit and kind.
    fn table_gap(&mut self, unit: u32, at: Span, kind: GapKind) {
        if self.table_gaps.insert((unit, kind)) {
            let place = self.place(at).unwrap_or(UsagePlace::NONE);
            self.out.unknowns.push(UnknownRow { unit, kind, place });
        }
    }

    /// The uses that may show in no row of the effects, for their gaps.
    fn unanswered(&mut self, effects: &FileEffects) {
        for found in effects.unanswered_uses() {
            let unit = u32::try_from(found.unit.index()).unwrap_or(u32::MAX);
            let _ = self.table_id(unit, found.at, &found.table);
        }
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
        let Some(table) = self.table_id(unit, effect.statement, &effect.table) else {
            return;
        };
        let Some(place) = self.place_or_gap(unit, effect.statement, GapKind::Unplaced) else {
            return;
        };
        let fields = self.field_set(table, &effect.fields);
        let access = self.access(table, effect.access.as_ref());
        let (how, abbreviated) = self.how_of(effect.at, table);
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
            how,
            abbreviated,
            no_file: no_file(&effect.table),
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
            let Some(other_table) = self.table_id(unit, join.at, &join.other_table) else {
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
    fn fields(&mut self, effects: &FileEffects, lookups: &[SemanticLookup]) {
        let mut found: Vec<FieldRow> = Vec::new();
        let mut spellings: Vec<(u32, Box<str>)> = Vec::new();
        for field_use in effects.field_uses() {
            let unit = u32::try_from(field_use.unit.index()).unwrap_or(u32::MAX);
            // The table may be a record of an unread superclass: the unit
            // carries the gap, and the use is no known use of the schema table.
            if field_use.unread {
                continue;
            }
            let Some(table) = self.table_id(unit, field_use.at, &field_use.table) else {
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
                no_file: no_file(&field_use.table),
            });
        }
        self.field_names(effects, lookups, &mut found, &mut spellings);
        self.group_fields(found, spellings);
    }

    /// Add to `found` the fields that a declaration or a trigger header names.
    fn field_names(
        &mut self,
        effects: &FileEffects,
        lookups: &[SemanticLookup],
        found: &mut Vec<FieldRow>,
        spellings: &mut Vec<(u32, Box<str>)>,
    ) {
        let mut seen: FxHashSet<(u32, u32)> = found
            .iter()
            .map(|row| (row.place.file.into(), row.place.start))
            .collect();
        let schema = self.schema;
        for lookup in lookups {
            let Named::Field(field) = lookup.named else {
                continue;
            };
            let Some(row) = schema
                .get_by_id(lookup.table)
                .and_then(|table| table.fields.get(usize::from(field)))
            else {
                continue;
            };
            if !self.room_for(found.len()) {
                break;
            }
            let unit = unit_at(effects, lookup.span);
            let Some(place) = self.place_or_gap(unit, lookup.span, GapKind::UnplacedName) else {
                continue;
            };
            if !seen.insert((place.file.into(), place.start)) {
                continue;
            }
            let written = self.text(lookup.span);
            if Some(written) != row.display_name.get(..written.len()) {
                spellings.push((row_id(found.len()), Box::from(written)));
            }
            found.push(FieldRow {
                unit,
                table: lookup.table,
                field,
                place,
                write: false,
                abbreviated: written.len() < row.display_name.len(),
                qualified: place_text_before(self.expanded.text.as_bytes(), lookup.span) == b'.',
                written_len: u16::try_from(written.len()).unwrap_or(u16::MAX),
                no_file: false,
            });
        }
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
            let Some(table) = self.table_id(unit, record.at, &record.table) else {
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

    fn table_names(&mut self, effects: &FileEffects, lookups: &[SemanticLookup]) {
        for name in effects.table_name_uses() {
            let unit = u32::try_from(name.unit.index()).unwrap_or(u32::MAX);
            if !self.room() {
                return;
            }
            let Some(place) = self.place_or_gap(unit, name.at, GapKind::UnplacedName) else {
                continue;
            };
            let named = (unit, name.id, place);
            self.table_name(named, name.at, &name.table, name.abbreviated);
        }
        // The names that no effect reports, one row for each place.
        // With two or more databases, `resolved_names` gives these.
        let one_database = !self.schema.is_multi();
        let mut seen = self.named_places();
        for lookup in lookups {
            match lookup.named {
                Named::UnplacedTable if self.room() => {
                    let place = self.place(lookup.span).unwrap_or(UsagePlace::NONE);
                    self.out.unknowns.push(UnknownRow {
                        unit: unit_at(effects, lookup.span),
                        kind: GapKind::UnknownTable,
                        place,
                    });
                }
                Named::Table if one_database => {
                    self.written_name(effects, &mut seen, lookup.table, lookup.span);
                }
                _ => {}
            }
        }
        self.out.spellings.sort();
    }

    /// Keep the names of a schema of two or more databases that the semantic
    /// pass resolved, in the order of the source.
    fn resolve_names(&mut self, semantic: &'a Semantic) {
        let resolutions = semantic
            .table_resolutions()
            .iter()
            .chain(semantic.operand_resolutions());
        for (&span, (resolution, key)) in resolutions {
            let part = self.name_part(span, key);
            let dot = self.text(span).contains('.');
            let how = match (semantic.table_bindings().get(&span), resolution) {
                (Some(binding), TableResolution::One(id)) if binds(binding, *id) => NameHow::Bound,
                _ if dot => NameHow::Qualified,
                _ => NameHow::Unqualified,
            };
            self.names.push(Name {
                span,
                part,
                resolution,
                key,
                how,
            });
        }
        self.names
            .sort_unstable_by_key(|name| (name.span.start, name.span.end));
        // An operand that a node of the tree holds too has one row.
        self.names
            .dedup_by(|a, b| a.span == b.span && a.key == b.key);
    }

    /// The table or sequence part of the name at `span`: what follows the
    /// last `.`, and the name inside the quotes of a run-time literal.
    fn name_part(&self, span: Span, key: &LookupKey) -> Span {
        let text = self.text(span);
        if key.kind == LookupKind::Runtime {
            let name: &str = &key.written;
            if let Some(at) = text.to_ascii_lowercase().rfind(name) {
                let start = span.start + u32::try_from(at).unwrap_or(0);
                let end = start + u32::try_from(name.len()).unwrap_or(0);
                return Span { start, end };
            }
        }
        let dot = text.rfind('.');
        Span {
            start: span.start + dot.map_or(0, |at| u32::try_from(at + 1).unwrap_or(0)),
            end: span.end,
        }
    }

    /// One lookup row for `key` at `part`.
    fn lookup_row(
        &mut self,
        effects: &FileEffects,
        (span, part): (Span, Span),
        key: &LookupKey,
        (answered, binding): (Answered, Binding),
    ) {
        if !self.room() {
            return;
        }
        let unit = unit_at(effects, span);
        let Some(place) = self.place_or_gap(unit, part, GapKind::UnplacedName) else {
            return;
        };
        let written = Box::from(self.text(part));
        self.out.lookups.push(LookupRow {
            unit,
            place,
            key: key.clone(),
            answered,
            binding,
            written,
        });
    }

    /// The lookup rows of a table name: its key, and that of the database a
    /// later layout may add for a qualifier that names none.
    fn table_lookups(&mut self, effects: &FileEffects, semantic: &Semantic, name: &Name<'_>) {
        let answered = answered_table(name.resolution);
        let binding = semantic.table_bindings().get(&name.span);
        let binding = binding.cloned().unwrap_or(Binding::None);
        let at = (name.span, name.part);
        if let TableResolution::NotKnown {
            qualifier_key: Some(qualifier_key),
            ..
        } = name.resolution
        {
            let answer = (answered.clone(), binding.clone());
            self.lookup_row(effects, at, qualifier_key, answer);
        }
        self.lookup_row(effects, at, name.key, (answered, binding));
    }

    /// The lookup rows of the sequence names and of the names that nothing
    /// answered, and the doubts of the sequence names.
    fn other_lookups(&mut self, effects: &FileEffects, semantic: &Semantic) {
        let mut sequences: Vec<_> = semantic.sequence_resolutions().iter().collect();
        sequences.sort_unstable_by_key(|(span, _)| (span.start, span.end));
        for (&span, (resolution, key)) in sequences {
            let part = self.name_part(span, key);
            let answered = answered_sequence(resolution);
            self.lookup_row(effects, (span, part), key, (answered, Binding::None));
            self.sequence_doubt(effects, (span, part), resolution);
        }
        let mut unanswered: Vec<_> = semantic.unanswered_lookups().iter().collect();
        // One span can ask in two scopes.
        unanswered.sort_unstable_by(|(a, x), (b, y)| {
            (a.start, a.end, key_order(x)).cmp(&(b.start, b.end, key_order(y)))
        });
        for (span, key) in unanswered {
            let part = self.name_part(*span, key);
            self.lookup_row(effects, (*span, part), key, (Answered::None, Binding::None));
        }
    }

    /// A sequence name that no database with a file can change is a use that
    /// no list holds.
    fn sequence_doubt(
        &mut self,
        effects: &FileEffects,
        (span, part): (Span, Span),
        resolution: &SequenceResolution,
    ) {
        let SequenceResolution::NotKnown {
            candidates, reason, ..
        } = resolution
        else {
            return;
        };
        let counted = match reason {
            NotKnownReason::NoFileQualifier => true,
            NotKnownReason::NoFile => candidates.is_empty(),
            NotKnownReason::UnknownQualifier
            | NotKnownReason::Binding
            | NotKnownReason::Fragment
            | NotKnownReason::UnreadBase
            | NotKnownReason::MetaschemaAbbreviation
            | NotKnownReason::TooManyCandidates
            | NotKnownReason::FieldPositionAbbreviation
            | NotKnownReason::UnknownSequenceDatabase => false,
        };
        if !counted || !self.room() {
            return;
        }
        let unit = unit_at(effects, span);
        let Some(place) = self.place(part) else {
            return;
        };
        self.out.doubts.push(DoubtRow {
            unit,
            table: None,
            place,
            candidate: false,
            doubt: Doubt::NoFile,
            how: NameHow::Unqualified,
            abbreviated: false,
        });
    }

    /// How the statement whose effect is `at` names `table`: the name at
    /// `at`, in it, or before the `.` of a field.
    fn how_of(&self, at: Span, table: TableId) -> (Option<NameHow>, bool) {
        let next = self
            .names
            .partition_point(|name| name.span.start < at.start);
        let inside = self.names.get(next).filter(|name| name.span.end <= at.end);
        let qualifier = next
            .checked_sub(1)
            .and_then(|before| self.names.get(before))
            .filter(|name| {
                name.span.end >= at.start
                    || (name.span.end + 1 == at.start
                        && place_text_before(self.expanded.text.as_bytes(), at) == b'.')
            });
        match inside.or(qualifier) {
            Some(name) => (Some(name.how), self.abbreviates(name.part, table)),
            None => (None, false),
        }
    }

    /// Whether the text at `part` is a proper prefix of the name of `table`.
    fn abbreviates(&self, part: Span, table: TableId) -> bool {
        let written = (part.end - part.start) as usize;
        self.schema
            .get_by_id(table)
            .is_some_and(|row| written < row.display_name.len())
    }

    /// A table-name row for a name with one answer that no effect reports, the
    /// gap of a name with none, and the doubt of each name that is not sure. A
    /// `LIKE`, a data source and a trigger header show in no other input.
    fn resolved_names(&mut self, effects: &FileEffects) {
        if self.names.is_empty() {
            return;
        }
        let mut seen = self.named_places();
        for at in 0..self.names.len() {
            let name = self.names[at];
            let unit = unit_at(effects, name.span);
            match self.answer(name.part, name.resolution) {
                // A literal is no place that a rename of the table edits.
                Answer::Table(table) if name.key.kind != LookupKind::Runtime => {
                    self.written_name(effects, &mut seen, table, name.part);
                }
                Answer::Table(_) => {}
                Answer::Gap(kind) => self.table_gap(unit, name.part, kind),
                Answer::Nothing => {}
            }
            self.doubts(unit, &name);
        }
        self.out.spellings.sort();
    }

    /// The rows that say that `name` is not sure to mean its table: one for
    /// each table it may be, when a database with no file or the bound names
    /// leave that open.
    fn doubts(&mut self, unit: u32, name: &Name<'_>) {
        let (tables, doubt, exact): (&[TableId], Doubt, bool) = match name.resolution {
            TableResolution::One(_) | TableResolution::Ambiguous { .. } => return,
            TableResolution::Uncertain { best, reason } => match reason {
                NotKnownReason::NoFile => (
                    std::slice::from_ref(best),
                    Doubt::NoFile,
                    matches!(self.answer(name.part, name.resolution), Answer::Table(_)),
                ),
                _ => return,
            },
            TableResolution::NotKnown {
                reason, candidates, ..
            } => match reason {
                NotKnownReason::NoFile | NotKnownReason::NoFileQualifier => {
                    (candidates, Doubt::NoFile, false)
                }
                NotKnownReason::Binding => (candidates, Doubt::NotCertain, false),
                NotKnownReason::UnknownQualifier
                | NotKnownReason::Fragment
                | NotKnownReason::UnreadBase
                | NotKnownReason::MetaschemaAbbreviation
                | NotKnownReason::TooManyCandidates
                | NotKnownReason::FieldPositionAbbreviation
                | NotKnownReason::UnknownSequenceDatabase => return,
            },
        };
        if tables.is_empty() && doubt == Doubt::NotCertain {
            return;
        }
        let Some(place) = self.place(name.part) else {
            return;
        };
        let row = |table: Option<TableId>, abbreviated: bool| DoubtRow {
            unit,
            table,
            place,
            candidate: table.is_some() && !exact,
            doubt,
            how: name.how,
            abbreviated,
        };
        if tables.is_empty() && self.room() {
            self.out.doubts.push(row(None, false));
        }
        for &table in tables {
            if !self.room() {
                return;
            }
            let abbreviated = self.abbreviates(name.part, table);
            self.out.doubts.push(row(Some(table), abbreviated));
        }
    }

    /// What a resolved name, written `part` with no database, is to the rows.
    fn answer(&self, part: Span, resolution: &TableResolution) -> Answer {
        match resolution {
            TableResolution::One(id) => Answer::Table(*id),
            TableResolution::Uncertain { best, reason } => {
                // An abbreviation may be the name of a table that no file
                // describes.
                let exact = self
                    .schema
                    .get_by_id(*best)
                    .is_some_and(|table| table.display_name.eq_ignore_ascii_case(self.text(part)));
                if exact && *reason == NotKnownReason::NoFile {
                    Answer::Table(*best)
                } else {
                    Answer::Gap(GapKind::UnknownTable)
                }
            }
            TableResolution::Ambiguous { .. } => Answer::Gap(GapKind::AmbiguousTable),
            TableResolution::NotKnown {
                reason, candidates, ..
            } => match not_known_gap(*reason, candidates.is_empty()) {
                Some(kind) => Answer::Gap(kind),
                None => Answer::Nothing,
            },
        }
    }

    /// The `(file, start)` of each table-name row.
    fn named_places(&self) -> FxHashSet<(u32, u32)> {
        let rows = self.out.tables.iter();
        rows.map(|row| (row.place.file.into(), row.place.start))
            .collect()
    }

    /// The row of the table name at `at`, unless its place has one.
    fn written_name(
        &mut self,
        effects: &FileEffects,
        seen: &mut FxHashSet<(u32, u32)>,
        table: TableId,
        at: Span,
    ) {
        let schema = self.schema;
        let Some(row) = schema.get_by_id(table) else {
            return;
        };
        if !self.room() {
            return;
        }
        let unit = unit_at(effects, at);
        let Some(place) = self.place_or_gap(unit, at, GapKind::UnplacedName) else {
            return;
        };
        if !seen.insert((place.file.into(), place.start)) {
            return;
        }
        let written = usize::try_from(at.end - at.start).unwrap_or(0);
        let abbreviated = written < row.display_name.len();
        self.table_name((unit, table, place), at, &row.display_name, abbreviated);
    }

    fn table_name(
        &mut self,
        (unit, table, place): (u32, TableId, UsagePlace),
        at: Span,
        schema_name: &str,
        abbreviated: bool,
    ) {
        let written: Box<str> = Box::from(self.text(at));
        let written_len = u16::try_from(written.len()).unwrap_or(u16::MAX);
        if *written != *schema_name.get(..written.len()).unwrap_or_default() {
            let row = row_id(self.out.tables.len());
            self.out.spellings.push((Spelling::Table(row), written));
        }
        // The names do not overlap, so their ends are in order too.
        let found = self.names.partition_point(|name| name.span.end < at.end);
        let name = self.names.get(found).filter(|name| name.span.end == at.end);
        let how = name.map(|name| name.how);
        let no_file = name.is_some_and(|name| {
            matches!(
                name.resolution,
                TableResolution::Uncertain {
                    reason: NotKnownReason::NoFile,
                    ..
                }
            )
        });
        self.out.tables.push(TableNameRow {
            unit,
            table,
            place,
            abbreviated,
            written_len,
            how,
            no_file,
        });
    }

    fn name_rows(&mut self, effects: &FileEffects, lookups: &[SemanticLookup]) {
        for lookup in lookups {
            let (field, copy) = match lookup.named {
                Named::CopiedField(field) => (field, true),
                Named::ExceptedField(field) => (field, false),
                _ => continue,
            };
            if !self.room() {
                return;
            }
            let unit = unit_at(effects, lookup.span);
            let Some(place) = self.place_or_gap(unit, lookup.span, GapKind::UnplacedName) else {
                continue;
            };
            self.out.names.push(NameRow {
                table: lookup.table,
                field,
                place,
                copy,
            });
        }
    }

    /// A gap for each table that only skipped text names and no row places
    /// there: the rows cannot say how the table is used. A row of the part
    /// after the `.` places `table.field` and `db.table`.
    fn skipped_names(&mut self, effects: &FileEffects, lookups: &[SemanticLookup]) {
        let skipped = lookups
            .iter()
            .filter(|lookup| lookup.named == Named::SkippedTable);
        let mut seen: Option<FxHashSet<(u32, u32)>> = None;
        for lookup in skipped {
            let seen = seen.get_or_insert_with(|| {
                let tables = self.out.tables.iter().map(|row| row.place);
                let fields = self.out.fields.iter().map(|row| row.place);
                let names = self.out.names.iter().map(|row| row.place);
                tables
                    .chain(fields)
                    .chain(names)
                    .map(|place| (place.file.into(), place.start))
                    .collect()
            });
            if !self.room() {
                return;
            }
            let place = self.place(lookup.span);
            let dotted = self.expanded.text.as_bytes().get(lookup.span.end as usize) == Some(&b'.');
            let covered = place.is_some_and(|p| {
                (dotted && seen.contains(&(p.file.into(), p.end.saturating_add(1))))
                    || !seen.insert((p.file.into(), p.start))
            });
            if covered {
                continue;
            }
            self.out.unknowns.push(UnknownRow {
                unit: unit_at(effects, lookup.span),
                kind: GapKind::SkippedStatement,
                place: place.unwrap_or(UsagePlace::NONE),
            });
        }
    }
}

/// Whether the bound names give `id`.
fn binds(binding: &Binding, id: TableId) -> bool {
    match binding {
        Binding::Bound(bound) => *bound == id,
        Binding::Many(candidates) => candidates.contains(&id),
        Binding::None | Binding::Unknown => false,
    }
}

/// Whether a database with no schema file could hold the name of `table`.
fn no_file(table: &Table) -> bool {
    matches!(table, Table::Database { no_file: true, .. })
}

/// A total order of the keys of one span, for a stable order of the rows.
fn key_order(key: &LookupKey) -> (&str, &str, u8) {
    let scope = match &key.scope {
        KeyScope::Any => "",
        KeyScope::In(database) => database,
        KeyScope::Runtime => ".",
    };
    (&key.written, scope, key.kind as u8)
}

/// What a table name meant, for its lookup row.
fn answered_table(resolution: &TableResolution) -> Answered {
    let tables = |ids: &[TableId]| ids.iter().map(|&id| SchemaName::Table(id)).collect();
    match resolution {
        TableResolution::One(id) => Answered::One(SchemaName::Table(*id)),
        TableResolution::Uncertain { best, .. } => {
            Answered::Unsure(tables(std::slice::from_ref(best)))
        }
        TableResolution::Ambiguous { candidates, .. } => Answered::Ambiguous(tables(candidates)),
        TableResolution::NotKnown { candidates, .. } => Answered::Unsure(tables(candidates)),
    }
}

/// What a sequence name meant, for its lookup row.
fn answered_sequence(resolution: &SequenceResolution) -> Answered {
    let sequences = |ids: &[SequenceId]| ids.iter().map(|&id| SchemaName::Sequence(id)).collect();
    match resolution {
        SequenceResolution::One(id) => Answered::One(SchemaName::Sequence(*id)),
        SequenceResolution::Uncertain { best, .. } => {
            Answered::Unsure(sequences(std::slice::from_ref(best)))
        }
        SequenceResolution::Ambiguous { candidates, .. } => {
            Answered::Ambiguous(sequences(candidates))
        }
        SequenceResolution::NotKnown { candidates, .. } => Answered::Unsure(sequences(candidates)),
    }
}

/// The innermost unit of `effects` that holds `span`, or the first one.
fn unit_at(effects: &FileEffects, span: Span) -> u32 {
    let holding = effects
        .units()
        .iter()
        .enumerate()
        .filter(|(_, unit)| unit.span.start <= span.start && span.end <= unit.span.end)
        .min_by_key(|(_, unit)| unit.span.end - unit.span.start);
    holding.map_or(0, |(at, _)| row_id(at))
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
