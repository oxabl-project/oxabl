//! The usage index: where a workspace reads and writes each table, field and
//! index of the schema (`docs/design/schema-usage.md`).
//!
//! Each file of a workspace pass keeps a [`FileUsage`], compact rows made from
//! the database effects of its analysis ([`FileUsage::of`]). Once for each
//! pass, a [`UsageIndex`] groups the rows of all files by table. The answers
//! ([`UsageIndex::table_usage`], [`UsageIndex::field_usage`],
//! [`UsageIndex::index_usage`], [`index_report`]) read one table's rows, never
//! the whole workspace.
//!
//! The rows hold the ids of one schema revision: a table is its [`TableId`], a
//! field or an index is its position in the table. A client that changes the
//! schema builds the rows again. An answer asked of another schema revision is
//! `None`.
//!
//! What a row cannot show is a gap ([`GapKind`]): a dynamic query, a field
//! named at run time, a statement the parser skipped, an include that did not
//! expand, a parse that recovered, a file past the work limit, text that no
//! file wrote. A gap can touch any table, so it is never counted as a use and
//! never as a proof that nothing uses a name.

mod build;
mod conflicts;
mod index;
mod judge;
mod places;
mod report;
mod uses;

use oxabl_effects::{
    IndexReason, IndexUnknown, JoinKind, JoinOp, Op, RecordUseKind, Shape, TieBreak,
};
use oxabl_flow::UnitKind;
use oxabl_schema::{Binding, LookupKey, SequenceId, TableId};
use oxabl_scope::ReadKind;
use std::path::PathBuf;

pub use conflicts::{Conflict, ConflictKind, NewName};
pub use index::{
    AccessUsage, DoubtCounts, EffectUsage, FieldSetUsage, FieldUsage, FieldUseRow, GAP_STEP,
    IndexChoice, IndexRow, IndexUsage, MAX_GAPS, MAX_NAME_PLACES, MAX_SEARCHES, NAMES_OPERATION,
    Page, PlaceUsage, ROW_STEP, SEARCH_STEP, SearchUsage, TableUsage, UnitUsage, UsageCounts,
    UsageGap, UsageIndex, Window,
};
pub use places::PlaceLines;
pub use report::{IndexReport, TableIndexReport, WholeSearch, index_report};
pub(crate) use uses::exact_table;
pub use uses::{
    ObjectUses, ReadFile, ShownUses, UsageUses, add_usage_line, resolve_table_name,
    table_candidates, usage_line,
};

/// Rows a file keeps at most. Past it the file keeps no more rows and says so
/// with [`GapKind::Truncated`].
pub const MAX_ROWS_PER_FILE: usize = 262_144;

/// Files one [`FileUsage`] places rows in: the root and its includes. A row in
/// a file past it is unplaced.
pub const MAX_FILES_PER_ROOT: usize = 65_000;

/// A span of bytes in one file of a [`FileUsage`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct UsagePlace {
    /// Index into [`FileUsage::files`]; 0 is the root.
    pub file: u16,
    pub start: u32,
    pub end: u32,
}

impl UsagePlace {
    /// The place of text that no file wrote.
    pub const NONE: UsagePlace = UsagePlace {
        file: u16::MAX,
        start: 0,
        end: 0,
    };

    /// Whether this is [`NONE`](Self::NONE).
    pub fn is_none(self) -> bool {
        self.file == u16::MAX
    }
}

/// A unit of a file (its main block, a procedure, a method, ...).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnitRow {
    pub kind: UnitKind,
    pub name: Option<Box<str>>,
    pub place: UsagePlace,
    /// The rows of [`FileUsage::fields`] of this unit: `start..end`.
    pub fields: (u32, u32),
}

impl UnitRow {
    /// The unit as a person names it: `main`, `procedure Recalc`.
    pub fn label(&self) -> String {
        match &self.name {
            Some(name) => format!("{} {name}", self.kind.as_str()),
            None => self.kind.as_str().to_string(),
        }
    }
}

/// How a search found its records.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AccessRow {
    Index {
        /// Position in `Table::indexes`.
        index: u16,
        reason: IndexReason,
        tie: TieBreak,
        whole: bool,
    },
    TableScan,
    Rowid,
    Unknown(IndexUnknown),
}

/// The fields of a statement's own buffer, as positions in `Table::fields`.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct FieldSetRow {
    pub read: Box<[u16]>,
    pub written: Box<[u16]>,
    pub all_read: bool,
    pub all_written: bool,
    /// The fields an `EXCEPT` list leaves out of `all_written`.
    pub except: Box<[u16]>,
}

/// How a statement names its table, with two or more databases.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NameHow {
    Qualified,
    /// The name of a default buffer that a statement before it opened.
    Bound,
    Unqualified,
}

impl NameHow {
    pub fn as_str(self) -> &'static str {
        match self {
            NameHow::Qualified => "qualified",
            NameHow::Bound => "bound",
            NameHow::Unqualified => "unqualified",
        }
    }
}

/// Why a written name is not sure to mean a table.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Doubt {
    /// A database with no schema file could hold the name.
    NoFile,
    /// The name can be one of several bound buffers.
    NotCertain,
}

/// A written name that a count of doubtful uses reads, with two or more
/// databases.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DoubtRow {
    pub unit: u32,
    /// The table; `None` for a name that no table of a database with files
    /// answers.
    pub table: Option<TableId>,
    pub place: UsagePlace,
    /// The name is not known to mean the table: this row is the only one the
    /// table has for it. It is information, and no reader takes it as a use
    /// or takes its absence as "not used".
    pub candidate: bool,
    pub doubt: Doubt,
    pub how: NameHow,
    pub abbreviated: bool,
}

/// A table or a sequence of the schema.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SchemaName {
    Table(TableId),
    Sequence(SequenceId),
}

/// What a name meant under the schema of the rows.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Answered {
    One(SchemaName),
    /// The name is not sure to mean any of these.
    Unsure(Box<[SchemaName]>),
    /// The compiler refuses the name (425, 3589).
    Ambiguous(Box<[SchemaName]>),
    /// Nothing held the name.
    None,
}

/// One name that asks the schema, with two or more databases: what a schema
/// change reaches a use by.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LookupRow {
    pub unit: u32,
    /// The table or sequence part of the name.
    pub place: UsagePlace,
    pub key: LookupKey,
    pub answered: Answered,
    /// What the bound default buffers gave the name, or
    /// [`Binding::None`].
    pub binding: Binding,
    /// The part at `place`, as written.
    pub written: Box<str>,
}

/// One effect of a statement on a database table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EffectRow {
    pub unit: u32,
    pub table: TableId,
    pub op: Op,
    pub lock: Option<&'static str>,
    pub read: Option<ReadKind>,
    pub shape: Shape,
    pub access: Option<AccessRow>,
    pub fields: FieldSetRow,
    pub place: UsagePlace,
    /// `None` with one database, and for a statement that names a buffer of
    /// its own.
    pub how: Option<NameHow>,
    /// The written table name is a proper prefix, with two or more databases.
    pub abbreviated: bool,
    /// A database with no schema file could hold the name.
    pub no_file: bool,
}

/// One reference to a field of a database table.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FieldRow {
    pub unit: u32,
    pub table: TableId,
    /// Position in `Table::fields`.
    pub field: u16,
    /// The name as written: the last `.` segment, no subscript.
    pub place: UsagePlace,
    /// The statement changes the field.
    pub write: bool,
    /// The written name is a proper prefix of the field's name.
    pub abbreviated: bool,
    /// A table or buffer name is written before the field name.
    pub qualified: bool,
    /// The length of the written name, in bytes.
    pub written_len: u16,
    /// A database with no schema file could hold the name of the table.
    pub no_file: bool,
}

/// Which fields a whole-record statement names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FieldListRow {
    All,
    Except(Box<[u16]>),
    Only(Box<[u16]>),
}

/// A statement that reads or writes a whole record or a field list.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RecordRow {
    pub unit: u32,
    pub table: TableId,
    pub place: UsagePlace,
    pub kind: RecordUseKind,
    pub list: FieldListRow,
}

impl RecordRow {
    /// Whether the statement names `field`.
    pub fn covers(&self, field: u16) -> bool {
        match &self.list {
            FieldListRow::All => true,
            FieldListRow::Except(names) => !names.contains(&field),
            FieldListRow::Only(names) => names.contains(&field),
        }
    }
}

/// A table named in the text: a read's buffer, or the `FOR` of a
/// `DEFINE BUFFER`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TableNameRow {
    pub unit: u32,
    pub table: TableId,
    pub place: UsagePlace,
    pub abbreviated: bool,
    pub written_len: u16,
    /// `None` with one database.
    pub how: Option<NameHow>,
    /// A database with no schema file could hold the name.
    pub no_file: bool,
}

/// A comparison of two fields of two tables in a phrase.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct JoinRow {
    pub unit: u32,
    /// The index, in [`FileUsage::effects`], of the search whose phrase holds
    /// the comparison. Two phrases of one statement are two searches.
    pub search: u32,
    pub table: TableId,
    pub field: u16,
    pub other_table: TableId,
    pub other_field: u16,
    pub op: JoinOp,
    pub kind: JoinKind,
    /// A top-level `AND` of the phrase: it holds for every record found.
    pub conjunct: bool,
    pub place: UsagePlace,
}

/// A name of a field that is no access of it, so no field row: only a change of
/// the schema reads it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct NameRow {
    pub table: TableId,
    pub field: u16,
    pub place: UsagePlace,
    /// Named through a temp-table that copies the field with `LIKE`; else in
    /// an `EXCEPT` list.
    pub copy: bool,
}

/// Why a unit's rows can be incomplete.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum GapKind {
    Dynamic,
    DynamicField,
    SkippedStatement,
    UnexpandedInclude,
    RecoveredParse,
    TooComplex,
    /// A table name the scope analysis could not place: the schema may have
    /// it, and the search is not in the rows (a class with a base class that
    /// is not read, a name an unread include defines).
    UnknownTable,
    /// A table name that more than one database answers: the compiler refuses
    /// it, and the rows name none of the tables.
    AmbiguousTable,
    /// A search is in text that no file wrote (a preprocessor value) or in a
    /// file past [`MAX_FILES_PER_ROOT`]: it can have chosen any index.
    Unplaced,
    /// A field, table name, record statement or join is in text that no file
    /// wrote. The search that holds it has a place and a known index, so no
    /// index is unknown for it; only a field or table answer is.
    UnplacedName,
    /// The file has more rows than [`MAX_ROWS_PER_FILE`].
    Truncated,
}

impl GapKind {
    /// Whether the gap can hold a search of any index. A field named at run
    /// time or a name with no place is no search.
    pub fn can_hold_search(self) -> bool {
        !matches!(self, GapKind::DynamicField | GapKind::UnplacedName)
    }

    /// The kebab-case name of the gap, as the wire and the reports write it.
    pub fn as_str(self) -> &'static str {
        match self {
            GapKind::Dynamic => "dynamic",
            GapKind::DynamicField => "dynamic-field",
            GapKind::SkippedStatement => "skipped-statement",
            GapKind::UnexpandedInclude => "unexpanded-include",
            GapKind::RecoveredParse => "recovered-parse",
            GapKind::TooComplex => "too-complex",
            GapKind::UnknownTable => "unknown-table",
            GapKind::AmbiguousTable => "ambiguous-table",
            GapKind::Unplaced => "unplaced",
            GapKind::UnplacedName => "unplaced-name",
            GapKind::Truncated => "truncated",
        }
    }
}

/// A unit that can touch any table in a way the rows do not show.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct UnknownRow {
    /// The unit, or `u32::MAX` for a gap of the file.
    pub unit: u32,
    pub kind: GapKind,
    pub place: UsagePlace,
}

/// What one root file of a workspace pass keeps.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct FileUsage {
    /// The files the places are in: the root, then each include that holds a
    /// row.
    pub files: Vec<PathBuf>,
    pub units: Vec<UnitRow>,
    pub effects: Vec<EffectRow>,
    /// Grouped by unit, in source order within a unit.
    pub fields: Vec<FieldRow>,
    pub records: Vec<RecordRow>,
    pub tables: Vec<TableNameRow>,
    pub joins: Vec<JoinRow>,
    pub names: Vec<NameRow>,
    pub unknowns: Vec<UnknownRow>,
    /// Empty with one database.
    pub doubts: Vec<DoubtRow>,
    /// One row for each name and key, in the order of the source within each
    /// kind of name. Empty with one database.
    pub lookups: Vec<LookupRow>,
    /// The written text of the field rows and table rows whose bytes are not
    /// the schema's spelling, by `(kind, row)`: the rows are read back with
    /// the schema's spelling cut to `written_len` unless a row is here.
    pub spellings: Vec<(Spelling, Box<str>)>,
    /// The file has more rows than [`MAX_ROWS_PER_FILE`].
    pub truncated: bool,
}

/// Which list a [`FileUsage::spellings`] row belongs to.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Spelling {
    Field(u32),
    Table(u32),
}

impl FileUsage {
    /// The root file.
    pub fn root(&self) -> Option<&std::path::Path> {
        self.files.first().map(PathBuf::as_path)
    }

    /// The rows of every list.
    pub fn row_count(&self) -> usize {
        self.effects.len()
            + self.fields.len()
            + self.records.len()
            + self.tables.len()
            + self.joins.len()
            + self.names.len()
            + self.unknowns.len()
            + self.doubts.len()
            + self.lookups.len()
    }

    /// The bytes the rows hold, for the memory estimate of a pass.
    pub fn estimated_bytes(&self) -> usize {
        use std::mem::size_of;
        let boxed = |set: &FieldSetRow| {
            (set.read.len() + set.written.len() + set.except.len()) * size_of::<u16>()
        };
        self.units.len() * size_of::<UnitRow>()
            + self.effects.len() * size_of::<EffectRow>()
            + self.effects.iter().map(|e| boxed(&e.fields)).sum::<usize>()
            + self.fields.len() * size_of::<FieldRow>()
            + self.records.len() * size_of::<RecordRow>()
            + self.tables.len() * size_of::<TableNameRow>()
            + self.joins.len() * size_of::<JoinRow>()
            + self.names.len() * size_of::<NameRow>()
            + self.unknowns.len() * size_of::<UnknownRow>()
            + self.doubts.len() * size_of::<DoubtRow>()
            + self
                .lookups
                .iter()
                .map(|row| row.written.len() + size_of::<LookupRow>())
                .sum::<usize>()
            + self
                .spellings
                .iter()
                .map(|(_, text)| text.len() + size_of::<(Spelling, Box<str>)>())
                .sum::<usize>()
            + self
                .files
                .iter()
                .map(|file| file.as_os_str().len())
                .sum::<usize>()
    }

    /// The name of a field row as written: its exact text when the schema's
    /// spelling differs, else the schema's spelling cut to its length.
    pub(crate) fn written_field(&self, row: usize, schema_name: &str) -> String {
        let Some(found) = self.fields.get(row) else {
            return String::new();
        };
        self.spelled(Spelling::Field(row_id(row)), schema_name, found.written_len)
    }

    /// The name of a table row as written; see [`written_field`](Self::written_field).
    pub(crate) fn written_table(&self, row: usize, schema_name: &str) -> String {
        let Some(found) = self.tables.get(row) else {
            return String::new();
        };
        self.spelled(Spelling::Table(row_id(row)), schema_name, found.written_len)
    }

    fn spelled(&self, key: Spelling, schema_name: &str, len: u16) -> String {
        if let Ok(at) = self
            .spellings
            .binary_search_by(|(known, _)| known.cmp(&key))
        {
            return self.spellings[at].1.to_string();
        }
        schema_name
            .get(..usize::from(len))
            .unwrap_or(schema_name)
            .to_string()
    }
}

/// A row position as the `u32` that the lists key by. Rows are bounded by
/// [`MAX_ROWS_PER_FILE`], far below `u32::MAX`.
pub(crate) fn row_id(row: usize) -> u32 {
    u32::try_from(row).unwrap_or(u32::MAX)
}
