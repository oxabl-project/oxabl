//! A delta `.df`: the directives that turn one schema into another.
//!
//! [`write_delta`] reads a [`SchemaDiff`] and the two schemas it was made from
//! and writes `ADD`, `UPDATE`, `RENAME` and `DROP` directives in the order of
//! `SCHEMA_ORDER` and `TABLE_ORDER`. It writes each `UPDATE` line with the
//! printer's own function, so a delta and a dump give an attribute the same
//! spelling, and it takes the attributes from the rows of the diff
//! (`attributes.rs`), so the two cannot disagree on what a change is.
//!
//! A change that no directive can make is never skipped: it is named in
//! [`DeltaError::NotWritable`]. The last guard is a check of the result: the
//! text is applied to the first schema with the loader's own rules, and what
//! comes out must have no difference from the second schema and no
//! diagnostic. A delta that fails it is refused, so no model quirk can make a
//! delta that looks right and is not.
//!
//! Some changes have no `UPDATE` and become a drop and an add of the object:
//! the data type or the extent of a field (the data of the field is lost, and
//! [`Delta::data_loss`] says so) and the field list of an index. So do the
//! indexes of a field whose `CASE-SENSITIVE` changes.
//!
//! The cost is linear in the objects and the attributes of the diff, plus one
//! copy of the first schema for the check.

use std::fmt;

use oxabl_common::FileId;
use rustc_hash::{FxHashMap, FxHashSet};

use super::hints::NameHint;
use super::{
    AttrChange, AttrClass, FieldDiff, IndexDiff, ObjectChange, RenameHints, SchemaDiff, TableDiff,
};
use crate::atom::fold_atom;
use crate::grammar::ObjectKind;
use crate::loader::SchemaLoader;
use crate::print::{
    AddObject, AttrText, AttrValue, LineEnd, ObjectName, PrintDirective, PrintOptions, Subject,
    attribute_text, fields_in_dump_order, indexes_in_dump_order, layout_position,
    print_directive_ended, trailer, trailer_count, update_lines,
};
use crate::schema::{Field, Index, Schema, Table, Trigger};

/// The id the check gives the text of the delta: no file of a loaded schema
/// has it.
const CHECK_FILE: u32 = u32::MAX - 1;

/// A delta, and what applying it loses.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Delta {
    /// The directives. Empty when the two schemas are the same.
    pub text: String,
    /// One line for each field that is dropped and added again, which loses
    /// its data: `t.f: the data type changes; the field is dropped and added`.
    pub data_loss: Vec<String>,
}

/// Why a delta cannot be written.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DeltaError {
    /// Each line names a change that no directive can make, or a delta that
    /// the check refused.
    NotWritable(Vec<String>),
}

impl fmt::Display for DeltaError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let DeltaError::NotWritable(lines) = self;
        write!(f, "no delta can be written:")?;
        for line in lines {
            write!(f, "\n  {line}")?;
        }
        Ok(())
    }
}

impl std::error::Error for DeltaError {}

/// A stage of the delta that is not tied to one table.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum SchemaStage {
    RenameTables,
    RenameSequences,
    AddTables,
    EachTable,
    AddSequences,
    UpdateSequences,
    DropTables,
    DropSequences,
}

/// A stage of the directives for one table that exists in both schemas.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TableStage {
    RenameFields,
    DropReplacedIndexes,
    DropRecreatedFields,
    AddFields,
    UpdateFields,
    RenameIndexes,
    AddIndexes,
    SetPrimaryIndex,
    SetInactiveIndexes,
    UpdateIndexes,
    DropIndexes,
    DropFields,
    UpdateTable,
}

/// The order of the schema-level stages. The writer runs them in this order.
///
/// This is not the order of `prodict/dump_inc.p`, which puts `DROP TABLE`
/// first, and not the order that the issue words ("drops last") for fields and
/// indexes. A row that depends on what OpenEdge accepts has the step of the
/// run that decided it; a row with no step is free (any order loads), and a row
/// that still waits for a run is marked `pending OpenEdge confirmation`.
static SCHEMA_ORDER: &[SchemaStage] = &[
    // Step DL03: a later directive names the table by its new name, and
    // OpenEdge refuses the old one after the rename.
    SchemaStage::RenameTables,
    // Step RN01: `RENAME SEQUENCE "old" TO "new"`, and `UPDATE SEQUENCE` names
    // the new name.
    SchemaStage::RenameSequences,
    SchemaStage::AddTables,
    // The changes of the tables that exist in both schemas, in `TABLE_ORDER`.
    SchemaStage::EachTable,
    SchemaStage::AddSequences,
    SchemaStage::UpdateSequences,
    // Step DL06: a dropped table and a dropped sequence are named by no other
    // directive, and OpenEdge loads them at the end.
    SchemaStage::DropTables,
    SchemaStage::DropSequences,
];

/// The order of the directives for one table that exists in both schemas.
static TABLE_ORDER: &[TableStage] = &[
    // Step DL03: the name of a renamed field is free before a directive names
    // it.
    TableStage::RenameFields,
    // Step DL04: an index that is dropped and added again has the same name,
    // so its drop comes first (`UPDATE INDEX` cannot change the fields); so
    // does the drop of an index that uses a field that is dropped and added
    // again, or whose `CASE-SENSITIVE` changes (step DL16).
    TableStage::DropReplacedIndexes,
    // Step DL05: a field whose data type changes is dropped and added again
    // with the same name (`UPDATE FIELD` refuses a new data type).
    TableStage::DropRecreatedFields,
    TableStage::AddFields,
    TableStage::UpdateFields,
    TableStage::RenameIndexes,
    // The new index has no `PRIMARY` and no `INACTIVE`: the next two stages
    // set them.
    TableStage::AddIndexes,
    // Step DL01: the new primary index comes before the old one is dropped, as
    // `dump_inc.p` writes it, so the table never has no index.
    TableStage::SetPrimaryIndex,
    TableStage::SetInactiveIndexes,
    TableStage::UpdateIndexes,
    // Step DL02: an index that uses a dropped field is dropped before the
    // field; OpenEdge refuses the load when the field goes first.
    TableStage::DropIndexes,
    // Step DL02.
    TableStage::DropFields,
    TableStage::UpdateTable,
];

impl RenameHints {
    /// These hints with each old name and new name swapped: the hints of
    /// the delta that goes the other way. The table of a field or index hint is
    /// the name of the table in the second schema, which is the first schema of
    /// the reverse.
    #[must_use]
    pub fn reversed(&self) -> RenameHints {
        let tables: FxHashMap<String, &str> = self
            .tables
            .iter()
            .map(|hint| (folded(&hint.old), hint.new.as_str()))
            .collect();
        RenameHints {
            tables: reverse_list(&self.tables, &tables),
            fields: reverse_list(&self.fields, &tables),
            indexes: reverse_list(&self.indexes, &tables),
            sequences: reverse_list(&self.sequences, &tables),
        }
    }
}

fn reverse_list(list: &[NameHint], tables: &FxHashMap<String, &str>) -> Vec<NameHint> {
    list.iter()
        .map(|hint| NameHint {
            line: hint.line,
            table: hint.table.as_deref().map(|table| {
                tables
                    .get(&folded(table))
                    .map_or(table, |new| *new)
                    .to_string()
            }),
            old: hint.new.clone(),
            new: hint.old.clone(),
        })
        .collect()
}

fn folded(name: &str) -> String {
    let atom = fold_atom(name);
    let text: &str = atom.as_ref();
    text.to_string()
}

/// What a delta changes besides the logical attributes.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct DeltaOptions {
    /// Write the changes of physical attributes (`AREA`, `BUFFER-POOL`, LOB
    /// storage) too. The default leaves them out, as `--schema-drift`
    /// compares only logical attributes: a database has its own areas, and
    /// OpenEdge keeps the area of an object that an `UPDATE` names (step DL11).
    pub physical: bool,
}

/// The delta that turns `a` into `b`, with the logical changes only.
/// `diff` must be `diff(a, b, hints)`. See [`write_delta_with`].
///
/// # Errors
///
/// As [`write_delta_with`].
pub fn write_delta(
    diff: &SchemaDiff,
    a: &Schema,
    b: &Schema,
    options: &PrintOptions,
) -> Result<Delta, DeltaError> {
    write_delta_with(diff, a, b, options, DeltaOptions::default())
}

/// The delta that turns `a` into `b`. `diff` must be `diff(a, b, hints)`.
///
/// `options.codepage` writes the trailer of a dump after the directives; with
/// none the text ends after the last directive. A new object keeps its `AREA`
/// in its `ADD`; the changes of physical attributes of objects that stay are
/// written only with `delta.physical`.
///
/// # Errors
///
/// [`DeltaError::NotWritable`] when a change has no directive, or when the
/// check of the result finds that the delta does not give `b`.
pub fn write_delta_with(
    diff: &SchemaDiff,
    a: &Schema,
    b: &Schema,
    options: &PrintOptions,
    delta: DeltaOptions,
) -> Result<Delta, DeltaError> {
    let logical;
    let diff = if delta.physical {
        diff
    } else {
        logical = diff.logical_only();
        &logical
    };
    let mut writer = Writer {
        a,
        b,
        line_end: options.line_end,
        out: String::new(),
        refused: Vec::new(),
        data_loss: Vec::new(),
    };
    for stage in SCHEMA_ORDER {
        writer.schema_stage(*stage, diff);
    }
    if !writer.refused.is_empty() {
        return Err(DeltaError::NotWritable(writer.refused));
    }
    if !diff.is_empty() {
        check(a, b, &writer.out, delta)?;
    }
    let mut text = writer.out;
    if let Some(codepage) = &options.codepage {
        let count = trailer_count(&text);
        text.push_str(&trailer(codepage, count, options.line_end));
    }
    Ok(Delta {
        text,
        data_loss: writer.data_loss,
    })
}

/// Apply `body` to `a` with the loader and compare with `b`.
fn check(a: &Schema, b: &Schema, body: &str, delta: DeltaOptions) -> Result<(), DeltaError> {
    let after = SchemaLoader::load_file_after(body, FileId::new(CHECK_FILE), a.clone());
    let mut problems: Vec<String> = after
        .diagnostics
        .iter()
        .map(|d| {
            format!(
                "the loader does not apply the delta: {} ({})",
                d.message, d.code.0
            )
        })
        .collect();
    let mut rest = super::diff(&after.folded, b, &RenameHints::default());
    if !delta.physical {
        rest = rest.logical_only();
    }
    problems.extend(
        rest.to_text()
            .lines()
            .map(|line| format!("the delta leaves a difference: {line}")),
    );
    if problems.is_empty() {
        Ok(())
    } else {
        Err(DeltaError::NotWritable(problems))
    }
}

struct Writer<'a> {
    a: &'a Schema,
    b: &'a Schema,
    line_end: LineEnd,
    out: String,
    refused: Vec<String>,
    data_loss: Vec<String>,
}

impl<'a> Writer<'a> {
    fn emit(&mut self, directive: &PrintDirective<'_>) {
        self.out
            .push_str(&print_directive_ended(directive, self.line_end));
    }

    fn refuse(&mut self, what: impl Into<String>) {
        self.refused.push(what.into());
    }

    fn schema_stage(&mut self, stage: SchemaStage, diff: &'a SchemaDiff) {
        match stage {
            SchemaStage::RenameTables => self.rename_tables(diff),
            SchemaStage::RenameSequences => self.rename_sequences(diff),
            SchemaStage::AddTables => self.add_tables(diff),
            SchemaStage::EachTable => self.each_table(diff),
            SchemaStage::AddSequences => self.add_sequences(diff),
            SchemaStage::UpdateSequences => self.update_sequences(diff),
            SchemaStage::DropTables => self.drop_tables(diff),
            SchemaStage::DropSequences => self.drop_sequences(diff),
        }
    }

    /// The table of the first schema that `t` stands for.
    fn table_a(&self, t: &TableDiff) -> Option<&'a Table> {
        match &t.change {
            ObjectChange::Renamed { from } => self.a.table(from),
            ObjectChange::Added => None,
            _ => self.a.table(&t.name),
        }
    }

    fn table_b(&self, t: &TableDiff) -> Option<&'a Table> {
        match &t.change {
            ObjectChange::Removed => None,
            _ => self.b.table(&t.name),
        }
    }

    fn rename_tables(&mut self, diff: &SchemaDiff) {
        let mut renames: Vec<(&str, &str)> = Vec::new();
        let mut case_only: Vec<(&str, &str)> = Vec::new();
        for t in &diff.tables {
            match &t.change {
                ObjectChange::Renamed { from } => renames.push((from, &t.name)),
                ObjectChange::Changed if has_name_change(&t.attributes) => {
                    let old = self.a.table(&t.name).map_or(&*t.name, |a| &*a.display_name);
                    case_only.push((old, &t.name));
                }
                _ => {}
            }
        }
        let occupied: FxHashSet<String> = self.a.tables().map(|(_, t)| folded(&t.name)).collect();
        for (from, to) in self.ordered("table", &renames, &occupied) {
            self.emit(&PrintDirective::Rename {
                from: ObjectName::Table(from),
                to,
            });
        }
        if !case_only.is_empty() {
            let taken: FxHashSet<String> = self
                .a
                .tables()
                .chain(self.b.tables())
                .map(|(_, t)| folded(&t.name))
                .collect();
            for (from, to) in case_only {
                self.case_rename(CaseKind::Table, from, to, &taken);
            }
        }
    }

    /// A rename that changes only the case of a name. OpenEdge refuses
    /// `RENAME TABLE "t" TO "T"` and the same for an index and a sequence ("the
    /// name exists") and loads the two steps through a name that is free (step
    /// DL12). A field has no such refusal and is renamed in one step.
    fn case_rename(&mut self, kind: CaseKind<'_>, from: &str, to: &str, taken: &FxHashSet<String>) {
        let temp = unused_name(taken);
        self.emit(&PrintDirective::Rename {
            from: kind.object(from),
            to: &temp,
        });
        self.emit(&PrintDirective::Rename {
            from: kind.object(&temp),
            to,
        });
    }

    fn rename_sequences(&mut self, diff: &SchemaDiff) {
        let mut renames: Vec<(&str, &str)> = Vec::new();
        let mut case_only: Vec<(&str, &str)> = Vec::new();
        for s in &diff.sequences {
            match &s.change {
                ObjectChange::Renamed { from } => renames.push((from, &s.name)),
                ObjectChange::Changed if has_name_change(&s.attributes) => {
                    let old = self
                        .a
                        .sequence(&s.name)
                        .map_or(&*s.name, |a| &*a.display_name);
                    case_only.push((old, &s.name));
                }
                _ => {}
            }
        }
        let occupied: FxHashSet<String> = self.a.sequences().map(|s| folded(&s.name)).collect();
        for (from, to) in self.ordered("sequence", &renames, &occupied) {
            self.emit(&PrintDirective::Rename {
                from: ObjectName::Sequence(from),
                to,
            });
        }
        if !case_only.is_empty() {
            let taken: FxHashSet<String> = self
                .a
                .sequences()
                .chain(self.b.sequences())
                .map(|s| folded(&s.name))
                .collect();
            for (from, to) in case_only {
                self.case_rename(CaseKind::Sequence, from, to, &taken);
            }
        }
    }

    /// `renames` (old name, new name) in an order in which no new name is
    /// taken when its rename runs. A name that stays taken, and a cycle (two
    /// objects that swap names), are refused.
    fn ordered<'n>(
        &mut self,
        kind: &str,
        renames: &[(&'n str, &'n str)],
        occupied: &FxHashSet<String>,
    ) -> Vec<(&'n str, &'n str)> {
        let keys: Vec<(String, String)> = renames
            .iter()
            .map(|(from, to)| (folded(from), folded(to)))
            .collect();
        match order_renames(&keys, occupied) {
            Ok(order) => order.into_iter().map(|at| renames[at]).collect(),
            Err(stuck) => {
                for at in stuck {
                    let (from, to) = renames[at];
                    self.refuse(format!(
                        "{kind}: {from} -> {to}: the new name is taken, or the renames swap names, so no order of RENAME directives works"
                    ));
                }
                Vec::new()
            }
        }
    }

    fn add_tables(&mut self, diff: &SchemaDiff) {
        for t in &diff.tables {
            if t.change != ObjectChange::Added {
                continue;
            }
            let Some(table) = self.table_b(t) else {
                self.refuse(format!("table {}: not in the second schema", t.name));
                continue;
            };
            self.emit(&PrintDirective::Add(AddObject::Table(table)));
            for field in fields_in_dump_order(table) {
                self.emit(&PrintDirective::Add(AddObject::Field { table, field }));
            }
            for index in indexes_in_dump_order(table) {
                self.emit(&PrintDirective::Add(AddObject::Index { table, index }));
            }
        }
    }

    fn each_table(&mut self, diff: &'a SchemaDiff) {
        for t in &diff.tables {
            if matches!(t.change, ObjectChange::Added | ObjectChange::Removed) {
                continue;
            }
            let (Some(ta), Some(tb)) = (self.table_a(t), self.table_b(t)) else {
                self.refuse(format!("table {}: not in both schemas", t.name));
                continue;
            };
            let plan = self.plan_table(t, ta, tb);
            for stage in TABLE_ORDER {
                self.table_stage(*stage, &plan);
            }
        }
    }

    fn add_sequences(&mut self, diff: &SchemaDiff) {
        for s in &diff.sequences {
            if s.change != ObjectChange::Added {
                continue;
            }
            match self.b.sequence(&s.name) {
                Some(sequence) => self.emit(&PrintDirective::Add(AddObject::Sequence(sequence))),
                None => self.refuse(format!("sequence {}: not in the second schema", s.name)),
            }
        }
    }

    fn update_sequences(&mut self, diff: &SchemaDiff) {
        for s in &diff.sequences {
            if !matches!(
                s.change,
                ObjectChange::Changed | ObjectChange::Renamed { .. }
            ) {
                continue;
            }
            let Some(new) = self.b.sequence(&s.name) else {
                self.refuse(format!("sequence {}: not in the second schema", s.name));
                continue;
            };
            let changes: Vec<&AttrChange> = s
                .attributes
                .iter()
                .filter(|c| c.keyword != "NAME")
                .collect();
            let label = format!("sequence {}", s.name);
            let attributes = self.lines(&label, Subject::Sequence(new), &changes, None);
            if !attributes.is_empty() {
                self.emit(&PrintDirective::Update {
                    object: ObjectName::Sequence(&s.name),
                    attributes,
                });
            }
        }
    }

    fn drop_tables(&mut self, diff: &SchemaDiff) {
        for t in &diff.tables {
            if t.change == ObjectChange::Removed {
                self.emit(&PrintDirective::Drop(ObjectName::Table(&t.name)));
            }
        }
    }

    fn drop_sequences(&mut self, diff: &SchemaDiff) {
        for s in &diff.sequences {
            if s.change == ObjectChange::Removed {
                self.emit(&PrintDirective::Drop(ObjectName::Sequence(&s.name)));
            }
        }
    }

    /// The lines of an `UPDATE` that set `changes` on `new`. A change that no
    /// line writes is refused with its object named by `label`. `triggers` is
    /// the triggers of the old and the new object, for the trigger keyword.
    fn lines(
        &mut self,
        label: &str,
        new: Subject<'_>,
        changes: &[&AttrChange],
        triggers: Option<(&[Trigger], &[Trigger])>,
    ) -> Vec<AttrText> {
        let kind = new.kind();
        let mut out = Vec::new();
        let mut changes = changes.to_vec();
        changes.sort_by_key(|c| layout_position(kind, &c.keyword));
        for change in changes {
            let keyword = change.keyword.as_str();
            if change.class == AttrClass::Physical && change.new.is_none() {
                // No directive makes an object leave its area (step DL11).
                self.refuse(format!(
                    "{label}: {keyword} {} -> (none): no directive clears a physical attribute",
                    change.old.as_deref().unwrap_or("(none)"),
                ));
                continue;
            }
            let written = match triggers {
                Some((old, new)) if keyword.ends_with("-TRIGGER") => {
                    Some(trigger_lines(kind, keyword, old, new))
                }
                // The value is the dump name that the diff compared, which is
                // the table's name when the table sets none: the loaded table
                // keeps its old name after a rename, so it is always written.
                _ if kind == ObjectKind::Table && keyword == "DUMP-NAME" => Some(vec![AttrText {
                    keyword: keyword.to_string(),
                    value: change.new.clone(),
                }]),
                _ => update_lines(new, keyword),
            };
            match written {
                Some(lines) => out.extend(lines),
                None => self.refuse(format!(
                    "{label}: {keyword} {} -> {} has no directive",
                    change.old.as_deref().unwrap_or("(none)"),
                    change.new.as_deref().unwrap_or("(none)"),
                )),
            }
        }
        out
    }
}

/// The triggers of a changed object: each new or changed trigger, then
/// `"event" DELETE` for each one that is gone.
fn trigger_lines(
    kind: ObjectKind,
    keyword: &str,
    old: &[Trigger],
    new: &[Trigger],
) -> Vec<AttrText> {
    let mut out = Vec::new();
    for trigger in new {
        if old.iter().any(|t| t == trigger) {
            continue;
        }
        out.extend(attribute_text(kind, keyword, &AttrValue::Trigger(trigger)));
    }
    for trigger in old {
        if !new
            .iter()
            .any(|t| t.event.eq_ignore_ascii_case(&trigger.event))
        {
            out.extend(attribute_text(
                kind,
                keyword,
                &AttrValue::TriggerDelete(&trigger.event),
            ));
        }
    }
    out
}

/// The kind of object that a case-only rename names, with the table of an
/// index.
#[derive(Clone, Copy)]
enum CaseKind<'t> {
    Table,
    Sequence,
    Index(&'t str),
}

impl CaseKind<'_> {
    fn object<'x>(&'x self, name: &'x str) -> ObjectName<'x> {
        match *self {
            CaseKind::Table => ObjectName::Table(name),
            CaseKind::Sequence => ObjectName::Sequence(name),
            CaseKind::Index(table) => ObjectName::Index { table, name },
        }
    }
}

/// A name that no object of `taken` (folded names) has.
fn unused_name(taken: &FxHashSet<String>) -> String {
    (1..=taken.len() + 1)
        .map(|n| format!("temp-{n}"))
        .find(|name| !taken.contains(name))
        .unwrap_or_else(|| format!("temp-{}", taken.len() + 1))
}

fn has_name_change(attributes: &[AttrChange]) -> bool {
    attributes.iter().any(|c| c.keyword == "NAME")
}

/// `pairs` (old key, new key) in an order in which each new key is free when
/// its rename runs, given the keys in `occupied`. `Err` holds the renames that
/// no order can run: a new key that stays taken, or a cycle.
fn order_renames(
    pairs: &[(String, String)],
    occupied: &FxHashSet<String>,
) -> Result<Vec<usize>, Vec<usize>> {
    let from_at: FxHashMap<&str, usize> = pairs
        .iter()
        .enumerate()
        .map(|(at, (from, _))| (from.as_str(), at))
        .collect();
    let mut blocker: Vec<Option<usize>> = vec![None; pairs.len()];
    let mut stuck = Vec::new();
    for (at, (_, to)) in pairs.iter().enumerate() {
        if !occupied.contains(to) {
            continue;
        }
        match from_at.get(to.as_str()) {
            Some(&other) => blocker[at] = Some(other),
            None => stuck.push(at),
        }
    }
    if !stuck.is_empty() {
        return Err(stuck);
    }
    // Each rename has at most one blocker, so the chains are paths or cycles.
    let mut state = vec![0u8; pairs.len()];
    let mut order = Vec::with_capacity(pairs.len());
    for start in 0..pairs.len() {
        let mut chain = Vec::new();
        let mut next = Some(start);
        while let Some(at) = next {
            match state[at] {
                2 => break,
                1 => return Err(chain),
                _ => {}
            }
            state[at] = 1;
            chain.push(at);
            next = blocker[at];
        }
        while let Some(at) = chain.pop() {
            state[at] = 2;
            order.push(at);
        }
    }
    Ok(order)
}

/// What one table that exists in both schemas needs, by stage.
struct TablePlan<'a> {
    /// The name of the table after the renames.
    name: &'a str,
    a: &'a Table,
    b: &'a Table,
    renames: Vec<(&'a Field, &'a Field)>,
    case_renames: Vec<(&'a Field, &'a Field)>,
    /// Indexes that are dropped before the fields change: one that is added
    /// again, and one that uses a field that is dropped and added again or
    /// whose `CASE-SENSITIVE` changes.
    drop_early: Vec<&'a Index>,
    /// The keys of the fields of the first schema that are dropped and added
    /// again.
    recreated: FxHashSet<&'a str>,
    drop_recreated: Vec<&'a Field>,
    /// The keys of the fields of the first schema whose `CASE-SENSITIVE`
    /// changes. OpenEdge refuses that `UPDATE FIELD` while an index, an
    /// inactive one too, holds the field (step DL16).
    recased: FxHashSet<&'a str>,
    add_fields: FxHashSet<&'a str>,
    update_fields: Vec<FieldUpdate<'a>>,
    index_renames: Vec<(&'a Index, &'a Index)>,
    index_case_renames: Vec<(&'a Index, &'a Index)>,
    add_indexes: FxHashSet<&'a str>,
    primary: Vec<&'a Index>,
    inactive: Vec<&'a Index>,
    update_indexes: Vec<IndexUpdate<'a>>,
    drop_indexes: Vec<&'a Index>,
    drop_fields: Vec<&'a Field>,
    update_table: Option<&'a TableDiff>,
}

impl TablePlan<'_> {
    /// Whether `index` of the first schema must go before the fields change.
    fn blocks_a_field_change(&self, index: &Index) -> bool {
        index.fields.iter().any(|f| {
            self.recreated.contains(f.name.as_str()) || self.recased.contains(f.name.as_str())
        })
    }
}

struct FieldUpdate<'a> {
    old: &'a Field,
    new: &'a Field,
    changes: Vec<&'a AttrChange>,
}

struct IndexUpdate<'a> {
    new: &'a Index,
    changes: Vec<&'a AttrChange>,
}

impl<'a> Writer<'a> {
    fn plan_table(&mut self, t: &'a TableDiff, ta: &'a Table, tb: &'a Table) -> TablePlan<'a> {
        let mut plan = TablePlan {
            name: &tb.display_name,
            a: ta,
            b: tb,
            renames: Vec::new(),
            case_renames: Vec::new(),
            drop_early: Vec::new(),
            recreated: FxHashSet::default(),
            drop_recreated: Vec::new(),
            recased: FxHashSet::default(),
            add_fields: FxHashSet::default(),
            update_fields: Vec::new(),
            index_renames: Vec::new(),
            index_case_renames: Vec::new(),
            add_indexes: FxHashSet::default(),
            primary: Vec::new(),
            inactive: Vec::new(),
            update_indexes: Vec::new(),
            drop_indexes: Vec::new(),
            drop_fields: Vec::new(),
            update_table: None,
        };
        self.plan_fields(t, &mut plan);
        self.plan_indexes(t, &mut plan);
        self.check_dropped_fields(&plan);
        if t.attributes.iter().any(|c| c.keyword != "NAME") {
            plan.update_table = Some(t);
        }
        plan
    }

    /// Sort the field changes of `t` into the plan.
    fn plan_fields(&mut self, t: &'a TableDiff, plan: &mut TablePlan<'a>) {
        for fd in &t.fields {
            let (old, new) = (field_a(plan.a, fd), plan.b.field(&fd.name));
            match (&fd.change, old, new) {
                (ObjectChange::Added, _, Some(new)) => {
                    plan.add_fields.insert(new.name.as_ref());
                }
                (ObjectChange::Removed, Some(old), _) => plan.drop_fields.push(old),
                (_, Some(old), Some(new)) => {
                    self.plan_field(&t.name, fd, (old, new), plan);
                }
                _ => self.refuse(format!("field {}.{}: not in both schemas", t.name, fd.name)),
            }
        }
    }

    fn plan_field(
        &mut self,
        table: &str,
        fd: &'a FieldDiff,
        (old, new): (&'a Field, &'a Field),
        plan: &mut TablePlan<'a>,
    ) {
        if let Some(why) = recreation(fd) {
            plan.recreated.insert(old.name.as_ref());
            plan.drop_recreated.push(old);
            plan.add_fields.insert(new.name.as_ref());
            self.data_loss.push(format!(
                "{table}.{}: the {why}; the field is dropped and added",
                fd.name
            ));
            return;
        }
        if matches!(fd.change, ObjectChange::Renamed { .. }) {
            plan.renames.push((old, new));
        } else if has_name_change(&fd.attributes) {
            plan.case_renames.push((old, new));
        }
        let changes: Vec<&AttrChange> = fd
            .attributes
            .iter()
            .filter(|c| c.keyword != "NAME")
            .collect();
        if changes.iter().any(|c| c.keyword == "CASE-SENSITIVE") {
            plan.recased.insert(old.name.as_ref());
        }
        if !changes.is_empty() {
            plan.update_fields.push(FieldUpdate { old, new, changes });
        }
    }

    fn plan_indexes(&mut self, t: &'a TableDiff, plan: &mut TablePlan<'a>) {
        let (ta, tb) = (plan.a, plan.b);
        let in_b: FxHashMap<&str, &Index> =
            tb.indexes.iter().map(|i| (i.name.as_ref(), i)).collect();
        let by_a: FxHashMap<String, &IndexDiff> = t
            .indexes
            .iter()
            .filter(|d| d.change != ObjectChange::Added)
            .map(|d| (index_key_a(d), d))
            .collect();
        for d in t.indexes.iter().filter(|d| d.change == ObjectChange::Added) {
            if let Some(new) = in_b.get(folded(&d.name).as_str()) {
                self.add_index(new, plan);
            }
        }
        for old in &ta.indexes {
            let blocks = plan.blocks_a_field_change(old);
            let Some(d) = by_a.get(old.name.as_str()) else {
                // Unchanged, but it must be out of the way of a field change.
                if let (true, Some(new)) = (blocks, in_b.get(old.name.as_str())) {
                    plan.drop_early.push(old);
                    self.add_index(new, plan);
                }
                continue;
            };
            if d.change == ObjectChange::Removed {
                if blocks {
                    plan.drop_early.push(old);
                } else {
                    plan.drop_indexes.push(old);
                }
                continue;
            }
            let Some(new) = in_b.get(folded(&d.name).as_str()) else {
                self.refuse(format!("index {}.{}: not in both schemas", t.name, d.name));
                continue;
            };
            if blocks || needs_replacing(d) {
                plan.drop_early.push(old);
                self.add_index(new, plan);
            } else {
                Self::plan_index_update(old, new, d, plan);
            }
        }
        if !plan.primary.is_empty() {
            return;
        }
        let cleared = t.indexes.iter().any(|d| {
            d.attributes
                .iter()
                .any(|c| c.keyword == "PRIMARY" && c.new.as_deref() == Some("no"))
        });
        if cleared && tb.indexes.iter().all(|i| !i.primary) {
            let message = format!(
                "table {}: the primary index is cleared and no index takes its place; no directive clears it",
                t.name
            );
            self.refuse(message);
        }
    }

    /// A new index, or an index that is dropped and added again.
    fn add_index(&mut self, new: &'a Index, plan: &mut TablePlan<'a>) {
        plan.add_indexes.insert(new.name.as_ref());
        if new.primary {
            plan.primary.push(new);
        }
        if new.inactive {
            plan.inactive.push(new);
        }
    }

    /// An index that stays: a rename, the primary and inactive flags, and the
    /// attributes that an `UPDATE INDEX` writes.
    fn plan_index_update(
        old: &'a Index,
        new: &'a Index,
        d: &'a IndexDiff,
        plan: &mut TablePlan<'a>,
    ) {
        if matches!(d.change, ObjectChange::Renamed { .. }) {
            plan.index_renames.push((old, new));
        } else if has_name_change(&d.attributes) {
            plan.index_case_renames.push((old, new));
        }
        let mut changes = Vec::new();
        for change in &d.attributes {
            match change.keyword.as_str() {
                "NAME" => {}
                "PRIMARY" if change.new.as_deref() == Some("yes") => plan.primary.push(new),
                "PRIMARY" => {}
                "INACTIVE" => plan.inactive.push(new),
                _ => changes.push(change),
            }
        }
        if !changes.is_empty() {
            plan.update_indexes.push(IndexUpdate { new, changes });
        }
    }

    /// A field that is dropped must be used by no index that stays.
    fn check_dropped_fields(&mut self, plan: &TablePlan<'_>) {
        let mut gone: FxHashSet<&str> = plan.drop_fields.iter().map(|f| f.name.as_ref()).collect();
        gone.extend(plan.recreated.iter().copied());
        let dropped: FxHashSet<&str> = plan
            .drop_indexes
            .iter()
            .chain(&plan.drop_early)
            .map(|i| i.name.as_ref())
            .collect();
        for index in plan
            .a
            .indexes
            .iter()
            .filter(|i| !dropped.contains(i.name.as_str()))
        {
            if let Some(part) = index.fields.iter().find(|f| gone.contains(f.name.as_str())) {
                self.refuse(format!(
                    "field {}.{}: dropped, and the index {} still uses it",
                    plan.name, part.display_name, index.display_name
                ));
            }
        }
    }
}

/// The key under which the index of `d` is found in the first schema.
fn index_key_a(d: &IndexDiff) -> String {
    match &d.change {
        ObjectChange::Renamed { from } => folded(from),
        _ => folded(&d.name),
    }
}

/// The field of the first schema that `fd` stands for.
fn field_a<'a>(ta: &'a Table, fd: &FieldDiff) -> Option<&'a Field> {
    match &fd.change {
        ObjectChange::Renamed { from } => ta.field(from),
        _ => ta.field(&fd.name),
    }
}

/// Why a field is dropped and added again: no `UPDATE FIELD` changes its data
/// type or its extent.
fn recreation(fd: &FieldDiff) -> Option<&'static str> {
    let has = |keyword: &str| fd.attributes.iter().any(|c| c.keyword == keyword);
    match (has("AS"), has("EXTENT")) {
        (true, true) => Some("data type and the extent change"),
        (true, false) => Some("data type changes"),
        (false, true) => Some("extent changes"),
        (false, false) => None,
    }
}

/// Whether the change of an index that stays needs a drop and an add: its
/// fields, its uniqueness, its word index or local flag, or an inactive index
/// that becomes active (an `UPDATE` only inactivates).
// pending OpenEdge confirmation (step DL13): that `UNIQUE`, `WORD` and
// `IS-LOCAL` cannot change with an `UPDATE`, and that an inactive index cannot
// become active with one. `INDEX-FIELD` is decided (step DL04).
fn needs_replacing(d: &IndexDiff) -> bool {
    d.attributes.iter().any(|c| match c.keyword.as_str() {
        "INDEX-FIELD" | "UNIQUE" | "WORD" | "IS-LOCAL" => true,
        "INACTIVE" => c.new.as_deref() == Some("no"),
        _ => false,
    })
}

impl<'a> Writer<'a> {
    fn table_stage(&mut self, stage: TableStage, plan: &TablePlan<'a>) {
        match stage {
            TableStage::RenameFields => self.rename_fields(plan),
            TableStage::DropReplacedIndexes => {
                for index in &plan.drop_early {
                    self.drop_index(plan, index);
                }
            }
            TableStage::DropRecreatedFields => {
                for field in &plan.drop_recreated {
                    self.drop_field(plan, field);
                }
            }
            TableStage::AddFields => self.add_fields(plan),
            TableStage::UpdateFields => self.update_fields(plan),
            TableStage::RenameIndexes => self.rename_indexes(plan),
            TableStage::AddIndexes => self.add_indexes(plan),
            TableStage::SetPrimaryIndex => {
                for index in &plan.primary {
                    self.emit(&PrintDirective::UpdatePrimaryIndex {
                        table: plan.name,
                        index: &index.display_name,
                    });
                }
            }
            // Step DL14: the form of `dump_inc.p`, `UPDATE INACTIVE INDEX "i" OF
            // "t"`.
            TableStage::SetInactiveIndexes => {
                for index in &plan.inactive {
                    self.emit(&PrintDirective::UpdateInactiveIndex {
                        table: plan.name,
                        index: &index.display_name,
                    });
                }
            }
            TableStage::UpdateIndexes => self.update_indexes(plan),
            TableStage::DropIndexes => {
                for index in &plan.drop_indexes {
                    self.drop_index(plan, index);
                }
            }
            TableStage::DropFields => {
                for field in &plan.drop_fields {
                    self.drop_field(plan, field);
                }
            }
            TableStage::UpdateTable => self.update_table(plan),
        }
    }

    fn drop_index(&mut self, plan: &TablePlan<'_>, index: &Index) {
        self.emit(&PrintDirective::Drop(ObjectName::Index {
            table: plan.name,
            name: &index.display_name,
        }));
    }

    fn drop_field(&mut self, plan: &TablePlan<'_>, field: &Field) {
        self.emit(&PrintDirective::Drop(ObjectName::Field {
            table: plan.name,
            name: &field.display_name,
        }));
    }

    fn rename_fields(&mut self, plan: &TablePlan<'_>) {
        if plan.renames.is_empty() && plan.case_renames.is_empty() {
            return;
        }
        let occupied: FxHashSet<String> = plan.a.fields.iter().map(|f| folded(&f.name)).collect();
        let renames: Vec<(&str, &str)> = plan
            .renames
            .iter()
            .map(|(old, new)| (old.display_name.as_str(), new.display_name.as_str()))
            .collect();
        let label = format!("field of {}", plan.name);
        for (from, to) in self.ordered(&label, &renames, &occupied) {
            self.emit(&PrintDirective::Rename {
                from: ObjectName::Field {
                    table: plan.name,
                    name: from,
                },
                to,
            });
        }
        for (old, new) in &plan.case_renames {
            self.emit(&PrintDirective::Rename {
                from: ObjectName::Field {
                    table: plan.name,
                    name: &old.display_name,
                },
                to: &new.display_name,
            });
        }
    }

    fn add_fields(&mut self, plan: &TablePlan<'_>) {
        for field in fields_in_dump_order(plan.b) {
            if plan.add_fields.contains(field.name.as_str()) {
                self.emit(&PrintDirective::Add(AddObject::Field {
                    table: plan.b,
                    field,
                }));
            }
        }
    }

    fn update_fields(&mut self, plan: &TablePlan<'_>) {
        for update in &plan.update_fields {
            let label = format!("field {}.{}", plan.name, update.new.display_name);
            let triggers = (update.old.triggers(), update.new.triggers());
            let attributes = self.lines(
                &label,
                Subject::Field(update.new),
                &update.changes,
                Some(triggers),
            );
            if !attributes.is_empty() {
                self.emit(&PrintDirective::Update {
                    object: ObjectName::Field {
                        table: plan.name,
                        name: &update.new.display_name,
                    },
                    attributes,
                });
            }
        }
    }

    fn rename_indexes(&mut self, plan: &TablePlan<'_>) {
        if plan.index_renames.is_empty() && plan.index_case_renames.is_empty() {
            return;
        }
        let occupied: FxHashSet<String> = plan.a.indexes.iter().map(|i| folded(&i.name)).collect();
        let renames: Vec<(&str, &str)> = plan
            .index_renames
            .iter()
            .map(|(old, new)| (old.display_name.as_str(), new.display_name.as_str()))
            .collect();
        let label = format!("index of {}", plan.name);
        for (from, to) in self.ordered(&label, &renames, &occupied) {
            self.emit(&PrintDirective::Rename {
                from: ObjectName::Index {
                    table: plan.name,
                    name: from,
                },
                to,
            });
        }
        if !plan.index_case_renames.is_empty() {
            let taken: FxHashSet<String> = plan
                .a
                .indexes
                .iter()
                .chain(&plan.b.indexes)
                .map(|i| folded(&i.name))
                .collect();
            for (old, new) in &plan.index_case_renames {
                let kind = CaseKind::Index(plan.name);
                self.case_rename(kind, &old.display_name, &new.display_name, &taken);
            }
        }
    }

    /// The indexes to add have neither `PRIMARY` nor `INACTIVE`: the stages
    /// after this one set them.
    fn add_indexes(&mut self, plan: &TablePlan<'_>) {
        for index in indexes_in_dump_order(plan.b) {
            if !plan.add_indexes.contains(index.name.as_str()) {
                continue;
            }
            let mut plain = index.clone();
            plain.primary = false;
            plain.inactive = false;
            self.emit(&PrintDirective::Add(AddObject::Index {
                table: plan.b,
                index: &plain,
            }));
        }
    }

    fn update_indexes(&mut self, plan: &TablePlan<'_>) {
        for update in &plan.update_indexes {
            let label = format!("index {}.{}", plan.name, update.new.display_name);
            let attributes = self.lines(&label, Subject::Index(update.new), &update.changes, None);
            if !attributes.is_empty() {
                self.emit(&PrintDirective::Update {
                    object: ObjectName::Index {
                        table: plan.name,
                        name: &update.new.display_name,
                    },
                    attributes,
                });
            }
        }
    }

    fn update_table(&mut self, plan: &TablePlan<'_>) {
        let Some(t) = plan.update_table else {
            return;
        };
        let changes: Vec<&AttrChange> = t
            .attributes
            .iter()
            .filter(|c| c.keyword != "NAME")
            .collect();
        let label = format!("table {}", plan.name);
        let triggers = (plan.a.triggers.as_slice(), plan.b.triggers.as_slice());
        let attributes = self.lines(&label, Subject::Table(plan.b), &changes, Some(triggers));
        if !attributes.is_empty() {
            self.emit(&PrintDirective::Update {
                object: ObjectName::Table(plan.name),
                attributes,
            });
        }
    }
}
