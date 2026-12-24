//! The data model: effects, index choices, units and their calls.

use std::sync::Arc;

use oxabl_ast::{NodeId, Span};
use oxabl_flow::{BlockId, UnitId, UnitKind};
use oxabl_index::calls::{CallKind, CallTarget};
use oxabl_schema::{Spelling, TableId};
use oxabl_scope::{BufferId, Lock, ReadKind, Table, UpdateKind};

/// What an effect does to a table.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Op {
    Read,
    Create,
    Update,
    Delete,
}

impl Op {
    /// Lowercase name used in dumps.
    pub fn as_str(self) -> &'static str {
        match self {
            Op::Read => "read",
            Op::Create => "create",
            Op::Update => "update",
            Op::Delete => "delete",
        }
    }

    /// Whether the operation writes the database.
    pub fn writes(self) -> bool {
        self != Op::Read
    }
}

/// How often a statement runs relative to the record loops and counted loops
/// around it (section 8.3): once, or once per row of `depth` nested loops of
/// its unit.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Shape {
    Once,
    /// Per row of `depth` (1 or more) record loops; nested when 2 or more.
    PerRow {
        depth: u8,
    },
}

impl Shape {
    /// A shape from a record-loop depth.
    pub fn from_depth(depth: u8) -> Shape {
        match depth {
            0 => Shape::Once,
            d => Shape::PerRow { depth: d },
        }
    }

    /// The record-loop depth (0 for once).
    pub fn depth(self) -> u8 {
        match self {
            Shape::Once => 0,
            Shape::PerRow { depth } => depth,
        }
    }

    /// Text used in dumps: `once`, `per-row`, `nested(2)`.
    pub fn render(self) -> String {
        match self {
            Shape::Once => "once".to_string(),
            Shape::PerRow { depth: 1 } => "per-row".to_string(),
            Shape::PerRow { depth } => format!("nested({depth})"),
        }
    }
}

/// Why the model picked an index (section 8.2).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum IndexReason {
    /// `USE-INDEX` names it.
    UseIndex,
    /// A `CONTAINS` on a field of this word index.
    Contains,
    /// `FIND t constant`: the primary index.
    KeyValue,
    /// Every component of this unique index has an active equality match.
    UniqueEquality,
    /// The most active equality matches on leading components.
    Equality,
    /// No equality match; an active range match on the first component.
    Range,
    /// No match; the most `BY` fields in index order.
    Sort,
    /// No match: the primary index.
    Primary,
}

impl IndexReason {
    /// Kebab-case name used in dumps and reports.
    pub fn as_str(self) -> &'static str {
        match self {
            IndexReason::UseIndex => "use-index",
            IndexReason::Contains => "contains",
            IndexReason::KeyValue => "key-value",
            IndexReason::UniqueEquality => "unique-equality",
            IndexReason::Equality => "equality",
            IndexReason::Range => "range",
            IndexReason::Sort => "sort",
            IndexReason::Primary => "primary",
        }
    }
}

/// How a tie between candidate indexes was broken.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TieBreak {
    /// One candidate only.
    None,
    /// Equal equality counts: an active range match on the next component.
    Range,
    /// Still equal: the most `BY` fields in index order.
    Sort,
    /// Still equal: the primary index is among them.
    Primary,
    /// Still equal: the first by name.
    Alphabetical,
}

impl TieBreak {
    /// Kebab-case name used in dumps.
    pub fn as_str(self) -> &'static str {
        match self {
            TieBreak::None => "none",
            TieBreak::Range => "range",
            TieBreak::Sort => "sort",
            TieBreak::Primary => "primary",
            TieBreak::Alphabetical => "alphabetical",
        }
    }
}

/// The index the model expects the compiler to use for a search.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexChoice {
    /// The index name, as defined.
    pub name: String,
    pub reason: IndexReason,
    pub tie: TieBreak,
    /// Leading components with an active equality match.
    pub equality: u8,
    /// The component after them has an active range match.
    pub range: bool,
    /// No bracket: the search reads the whole index (XREF `WHOLE-INDEX`).
    pub whole: bool,
    /// The phrase has a condition: a `WHERE`, an `OF` join or a key value.
    /// With no condition, a whole-index search is what the statement asks for.
    pub criteria: bool,
    /// An active, non-word, unique index of the table has an equality match on
    /// every component (the fields of an `OF` join included): a `FIND` finds
    /// at most one record.
    pub unique_match: bool,
    /// The components of the index, in order.
    pub parts: Arc<[IndexPart]>,
    /// The fields (folded) that the criteria match by equality, an `OF` join
    /// included.
    pub fixed: Vec<Arc<str>>,
    /// The `BY` and `BREAK BY` items of a `FOR`, `PRESELECT` or `OPEN QUERY`,
    /// in order. Empty for a `FIND` and a `CAN-FIND`, and for the records
    /// after the first of a `FOR`.
    pub sort: Vec<SortKey>,
    /// `NOT f` and `f <> YES` terms of the criteria, which bracket no index.
    pub negated: Vec<Negation>,
}

// Each access that searches an index holds one.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<IndexChoice>() <= 120);

impl IndexChoice {
    /// Whether the criteria match `field` (folded) by equality.
    pub fn fixes(&self, field: &str) -> bool {
        self.fixed.iter().any(|f| **f == *field)
    }
}

/// One component of an index.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexPart {
    /// The folded field name.
    pub field: String,
    pub descending: bool,
}

/// One `BY` item of a record phrase.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SortKey {
    /// The item, from its `BY` to its end, `DESCENDING` included.
    pub at: Span,
    /// The folded field of the phrase's table, `None` for an expression or a
    /// name that is not a field of it.
    pub field: Option<String>,
    pub descending: bool,
}

/// How a term of the criteria negates a logical field.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NegationKind {
    /// `NOT f`.
    Not,
    /// `f <> c` for the logical constant `c` (`YES`, `NO`, `TRUE`, `FALSE`),
    /// which is the value of `c`.
    NotEqual(bool),
}

/// A term `NOT f` or `f <> c` of the criteria, in which `f` is a field of the
/// phrase's table. Such a term brackets no index, whatever the indexes are.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Negation {
    pub kind: NegationKind,
    /// The folded field name.
    pub field: String,
    /// The term, from its first to its last token.
    pub at: Span,
    /// The index that `f = c` would bracket with more equality matches than
    /// the search gets now; `None` when no index of the table gives more, and
    /// when `USE-INDEX` names the index.
    pub gain: Option<NegationGain>,
}

/// What an equality match on a negated logical field would bracket.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NegationGain {
    /// The index, as defined.
    pub index: String,
    /// Its leading components that the criteria would match by equality.
    pub equality: u8,
}

/// Why the model does not name an index.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum IndexUnknown {
    /// No schema is loaded.
    NoSchema,
    /// The schema (or the file, for a temp-table) does not define the table.
    UnknownTable,
    /// `USE-INDEX` names no index of the table, neither by its exact name nor
    /// as a prefix of one (compile error 229).
    UnknownIndex,
    /// `USE-INDEX` names an index the table has, but it is inactive. The
    /// program compiles and fails at run time (error 995), so the model names
    /// no index.
    InactiveIndex,
    /// The compiler may combine several indexes (`OR`, or `AND` over full
    /// equality matches of several indexes) in a `FOR`, `PRESELECT` or
    /// `OPEN QUERY`.
    MultiIndex,
    /// `OF` names a table with no unique index the two tables share.
    OfJoin,
    /// Text the preprocessor did not expand is in the phrase.
    Unexpanded,
    /// The phrase could not be read.
    Unreadable,
    /// A `CONTAINS` on a field with no word index.
    NoWordIndex,
    /// A name in a criterion is no field of the phrase's table and no name
    /// the file declares: it may be a member the file does not show (an
    /// inherited property, a variable of an include that did not arrive), or
    /// an abbreviation of a field. The model does not choose.
    UnresolvedName,
    /// `USE-INDEX` names a prefix of several indexes of the table. The
    /// compiler's choice is not known to the model.
    AmbiguousIndex,
    /// The table may be a record that an unread superclass defines instead of
    /// the table of the schema, so the search may not be a search of it.
    UnplacedTable,
}

impl IndexUnknown {
    /// Kebab-case name used in dumps and reports.
    pub fn as_str(self) -> &'static str {
        match self {
            IndexUnknown::NoSchema => "no-schema",
            IndexUnknown::UnknownTable => "unknown-table",
            IndexUnknown::UnknownIndex => "unknown-index",
            IndexUnknown::InactiveIndex => "inactive-index",
            IndexUnknown::MultiIndex => "multi-index",
            IndexUnknown::OfJoin => "of-join",
            IndexUnknown::Unexpanded => "unexpanded",
            IndexUnknown::Unreadable => "unreadable",
            IndexUnknown::NoWordIndex => "no-word-index",
            IndexUnknown::UnresolvedName => "unresolved-name",
            IndexUnknown::AmbiguousIndex => "ambiguous-index",
            IndexUnknown::UnplacedTable => "unplaced-table",
        }
    }
}

/// How a search finds its records.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Access {
    Index(IndexChoice),
    /// `TABLE-SCAN`: no index.
    TableScan,
    /// `WHERE ROWID(b) = ...` or `RECID(b) = ...`: no index.
    Rowid(RowidKey),
    Unknown(IndexUnknown),
}

// Each effect holds one inline.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Access>() <= 120);

/// Where the value of a `ROWID`/`RECID` search comes from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RowidKey {
    /// A record the program already holds (`ROWID(b)` of another buffer, a
    /// variable, a literal): the search fetches that record again, mostly to
    /// lock it.
    Record,
    /// A field of another buffer that stores a record id: the search follows
    /// a reference, like a join.
    Field,
}

/// What the key of a search inside a loop depends on.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LoopKey {
    /// The search names nothing that the loop changes, and the loop does not
    /// write the table: every pass asks for the same record.
    Invariant,
    /// The key uses a record that the loop reads, or its counter, under these
    /// names as written.
    Row(Vec<String>),
}

/// The form of a `FIND`: which record of the matches it reads.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FindForm {
    /// No `FIRST`, `LAST`, `NEXT`, `PREV` or `CURRENT`: the phrase must match
    /// one record, and the compiler's run time raises an error for more.
    Unique,
    First,
    Last,
    Next,
    Prev,
    Current,
}

/// One database or temp-table effect of a statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Effect {
    pub unit: UnitId,
    /// The innermost block of the statement (for a `FOR` phrase, the `FOR`
    /// block).
    pub block: BlockId,
    /// The buffer name in the statement, or the field for an assignment.
    pub at: Span,
    /// The statement the effect is in (for a write, the same as `at`).
    pub statement: Span,
    /// The statement's node, which the writes of one `ASSIGN` share.
    pub stmt: Option<NodeId>,
    pub table: Table,
    pub op: Op,
    /// The statement form of a read; `None` for a write.
    pub read: Option<ReadKind>,
    /// The lock of a read; `None` for a write.
    pub lock: Option<Lock>,
    pub shape: Shape,
    /// The innermost loop of the unit the statement runs in once per row, when
    /// [`shape`](Self::shape) is per-row. A read skips a counted loop whose
    /// counter its search does not use, so it may then be `None`.
    pub per_row_of: Option<BlockId>,
    /// [`per_row_of`](Self::per_row_of) is a counted loop (`i = a TO b`).
    pub counted_loop: bool,
    /// For a `FIND` or `CAN-FIND` of a database table in a loop, what its key
    /// depends on; `None` when that is not established.
    pub loop_key: Option<LoopKey>,
    /// How a search finds its records. `None` for a write, a `GET`, and
    /// `FIND CURRENT`, which do not search.
    pub access: Option<Access>,
    /// The form of a `FIND`; `None` for every other effect.
    pub find: Option<FindForm>,
    /// The `USE-INDEX` name as written, when the phrase has one.
    pub use_index: Option<String>,
    /// What is wrong with that name, whatever the access is.
    pub use_index_fault: Option<UseIndexFault>,
    /// The buffer the effect reads or writes; `None` when it does not
    /// resolve.
    pub buffer: Option<BufferId>,
    /// The fields the statement shows (see [`FieldSet`]).
    pub fields: FieldSet,
    /// The conditions of a search that compare a field with a field of
    /// another buffer, in source order. Empty for a write.
    pub joins: Vec<Join>,
}

// A file keeps one for each database access.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Effect>() <= 424);

/// How a statement reaches one field.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FieldAccess {
    Read,
    /// An assignment target, `UPDATE`, `SET`, `IMPORT` or `INSERT` of the
    /// field.
    Write(UpdateKind),
}

/// One reference to a field of a database table or temp-table that the table
/// has, in a statement the model reads. A name that is no field of its table
/// is not here, and neither is a dynamic access ([`EffectUnknown::DynamicField`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FieldUse {
    pub unit: UnitId,
    pub block: BlockId,
    pub buffer: BufferId,
    /// The buffer's table.
    pub table: Table,
    /// The field name as written: the last `.` segment, with no subscript.
    pub at: Span,
    pub statement: Span,
    /// The table's own spelling of the field.
    pub field: String,
    pub access: FieldAccess,
    /// The written name is a proper prefix of [`field`](Self::field), ASCII
    /// case ignored.
    pub abbreviated: bool,
    /// The buffer's table may be a record that an unread superclass defines
    /// instead: the use is a use of the schema table only if none exists.
    pub unread: bool,
}

// A file keeps one for each use of a field.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<FieldUse>() <= 144);

/// The fields a whole-record statement names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FieldList {
    All,
    /// Every field but these (the table's own spelling).
    Except(Vec<String>),
    /// These fields only (the table's own spelling).
    Only(Vec<String>),
}

/// What a whole-record statement does with a record.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum RecordUseKind {
    BufferCopySource,
    BufferCopyTarget,
    RawTransferSource,
    RawTransferTarget,
    Export,
    Import,
    /// `UPDATE`, `SET` or `INSERT` of a record.
    Input,
    /// `DISPLAY b [EXCEPT f ...]`.
    Display,
    /// `BUFFER-COMPARE a [USING f ... | EXCEPT f ...] TO b`: each side is one
    /// use.
    BufferCompare,
}

impl RecordUseKind {
    /// Kebab-case name used in dumps.
    pub fn as_str(self) -> &'static str {
        match self {
            RecordUseKind::BufferCopySource => "buffer-copy-source",
            RecordUseKind::BufferCopyTarget => "buffer-copy-target",
            RecordUseKind::RawTransferSource => "raw-transfer-source",
            RecordUseKind::RawTransferTarget => "raw-transfer-target",
            RecordUseKind::Export => "export",
            RecordUseKind::Import => "import",
            RecordUseKind::Input => "input",
            RecordUseKind::Display => "display",
            RecordUseKind::BufferCompare => "buffer-compare",
        }
    }

    /// Whether the statement writes the record.
    pub fn writes(self) -> bool {
        matches!(
            self,
            RecordUseKind::BufferCopyTarget
                | RecordUseKind::RawTransferTarget
                | RecordUseKind::Import
                | RecordUseKind::Input
        )
    }
}

/// A statement that reads or writes a whole record or a list of its fields.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RecordUse {
    pub unit: UnitId,
    pub block: BlockId,
    pub buffer: BufferId,
    pub table: Table,
    /// The buffer name in the statement.
    pub at: Span,
    pub statement: Span,
    pub kind: RecordUseKind,
    pub fields: FieldList,
    /// The table may be a record that an unread superclass defines instead
    /// (`oxabl_scope::Buffer::unread`): the statement is a use of the table
    /// only if the class defines no record of that name.
    pub unread: bool,
}

// A file keeps one for each use of a record.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<RecordUse>() <= 152);

/// The fields an effect shows: what the statement says about its own buffer,
/// not every field it reads.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct FieldSet {
    /// The table's own spelling, in source order, each once.
    pub read: Vec<String>,
    pub written: Vec<String>,
    /// The statement reads every field of the record.
    pub all_read: bool,
    /// The statement writes every field of the record, or every field but a
    /// list.
    pub all_written: bool,
    /// The fields an `EXCEPT` list leaves out of a whole-record write, in the
    /// table's own spelling. Only with `all_written`.
    pub except: Vec<String>,
}

/// A table name written in a statement, with its schema spelling.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TableNameUse {
    pub unit: UnitId,
    pub at: Span,
    /// The schema's spelling of the table.
    pub table: String,
    /// The display name of its database, in a schema of two or more
    /// databases.
    pub database: Option<String>,
    pub id: TableId,
    /// The written name is shorter than the schema name.
    pub abbreviated: bool,
    /// How to write the full name at `at`, for an abbreviated name.
    pub spelling: Spelling,
}

// A file keeps one for each use of a table name.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<TableNameUse>() <= 72);

/// A use of a table that no one name answers: its table is
/// [`Table::Ambiguous`] or [`Table::NotKnown`]. Only a schema of two or more
/// databases gives one.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnansweredUse {
    pub unit: UnitId,
    /// The reference, the read or the name of the defined buffer.
    pub at: Span,
    pub table: Table,
}

// A file keeps one for each use that no table answers.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<UnansweredUse>() <= 104);

/// Where a join condition comes from.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum JoinKind {
    Where,
    Of,
}

impl JoinKind {
    /// Lowercase name used in reports.
    pub fn as_str(self) -> &'static str {
        match self {
            JoinKind::Where => "where",
            JoinKind::Of => "of",
        }
    }
}

/// The comparison of a join condition.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum JoinOp {
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
    Begins,
    Matches,
}

impl JoinOp {
    /// Lowercase name used in reports.
    pub fn as_str(self) -> &'static str {
        match self {
            JoinOp::Eq => "eq",
            JoinOp::Ne => "ne",
            JoinOp::Lt => "lt",
            JoinOp::Le => "le",
            JoinOp::Gt => "gt",
            JoinOp::Ge => "ge",
            JoinOp::Begins => "begins",
            JoinOp::Matches => "matches",
        }
    }
}

/// A condition of a search that compares a field of the searched table with a
/// field of another buffer.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Join {
    /// The searched table's spelling of its field.
    pub field: String,
    /// The other buffer, as written.
    pub other_buffer: String,
    pub other_table: Table,
    /// The other table's spelling of its field.
    pub other_field: String,
    pub op: JoinOp,
    pub kind: JoinKind,
    /// The comparison, or the `OF name` phrase.
    pub at: Span,
    /// A top-level `AND` of the phrase: it holds for every record found.
    pub conjunct: bool,
}

// A file keeps one for each join.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Join>() <= 176);

/// What is wrong with a `USE-INDEX` name.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum UseIndexFault {
    /// The name is no index of the table, and no prefix of one (compile error
    /// 229).
    Unknown,
    /// The index is inactive: the program compiles and fails at run time
    /// (error 995).
    Inactive,
}

impl UseIndexFault {
    /// Kebab-case name used in dumps.
    pub fn as_str(self) -> &'static str {
        match self {
            UseIndexFault::Unknown => "unknown",
            UseIndexFault::Inactive => "inactive",
        }
    }
}

/// Why a unit's effects may be incomplete.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum EffectUnknown {
    /// A dynamic query or buffer reads or writes tables the compiler does not
    /// see (`CREATE QUERY`, `QUERY-PREPARE`, `h:FIND-FIRST(...)`,
    /// `h:BUFFER-CREATE()`).
    Dynamic,
    /// A statement the parser skips names a database buffer.
    SkippedStatement,
    /// A read or a write of a table the loaded schema does not have, and
    /// cannot have under that name: it is no table of the schema and no
    /// leading part of one.
    UnknownTable,
    /// A read or a write of a name that may be a table of the loaded schema
    /// that the analysis could not place: the leading part of two tables, a
    /// name that an include or a superclass that was not read can define. A
    /// use of it may be a use of a table of the schema.
    UnplacedTable,
    /// No schema is loaded: a name may be a field.
    NoSchema,
    /// An include was not expanded.
    UnexpandedInclude,
    /// The parse recovered from an error.
    RecoveredParse,
    /// Past the scope analysis's work budget.
    TooComplex,
    /// `BUFFER-FIELD(`, `h::name` or `:BUFFER-VALUE`: a field named at run
    /// time.
    DynamicField,
}

impl EffectUnknown {
    /// Kebab-case name used in dumps and reports.
    pub fn as_str(self) -> &'static str {
        match self {
            EffectUnknown::Dynamic => "dynamic",
            EffectUnknown::SkippedStatement => "skipped-statement",
            EffectUnknown::UnknownTable => "unknown-table",
            EffectUnknown::UnplacedTable => "unplaced-table",
            EffectUnknown::NoSchema => "no-schema",
            EffectUnknown::UnexpandedInclude => "unexpanded-include",
            EffectUnknown::RecoveredParse => "recovered-parse",
            EffectUnknown::TooComplex => "too-complex",
            EffectUnknown::DynamicField => "dynamic-field",
        }
    }
}

/// A call of one unit, with the shape it runs in.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnitCall {
    pub at: Span,
    pub block: BlockId,
    pub kind: CallKind,
    pub target: CallTarget,
    pub shape: Shape,
}

// A file keeps one for each call of a routine.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<UnitCall>() <= 64);

/// The direct effects of one unit.
#[derive(Debug, Clone)]
pub struct UnitEffects {
    pub unit: UnitId,
    pub kind: UnitKind,
    pub name: Option<String>,
    pub span: Span,
    pub parent: Option<UnitId>,
    /// Indexes into [`FileEffects::effects`](crate::FileEffects::effects), in source order.
    pub effects: Vec<u32>,
    pub calls: Vec<UnitCall>,
    /// Why the effects may be incomplete, with a site; one per reason.
    pub unknown: Vec<(EffectUnknown, Span)>,
}

// A file keeps one for each routine.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<UnitEffects>() <= 120);
