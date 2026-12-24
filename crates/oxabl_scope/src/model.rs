//! The data model: buffers and their scopes, transaction blocks, record reads.

use std::borrow::Cow;
use std::cmp::Ordering;
use std::hash::{Hash, Hasher};

use oxabl_ast::{NodeId, Span};
use oxabl_flow::{BlockId, BlockKind, UnitId, UnitKind};
use oxabl_schema::{Candidates, LookupKey, NotKnownReason, TableId};

/// A buffer of one file, an index into [`FileScopes::buffers`](crate::FileScopes::buffers).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct BufferId(pub(crate) u32);

impl BufferId {
    /// The raw index.
    pub const fn index(self) -> usize {
        self.0 as usize
    }
}

/// How a buffer comes to exist.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum BufferKind {
    /// The default buffer of a database table or temp-table.
    Default,
    /// `DEFINE BUFFER b FOR t`.
    Defined,
    /// `DEFINE NEW SHARED BUFFER` or `NEW GLOBAL SHARED`: scoped to the main
    /// block of the defining procedure.
    NewShared,
    /// `DEFINE SHARED BUFFER`: the producer's buffer.
    Shared,
    /// `DEFINE PARAMETER BUFFER`: the caller's buffer.
    Parameter,
    /// A buffer of a database trigger (`TRIGGER PROCEDURE FOR WRITE OF t NEW
    /// BUFFER n`, `ON WRITE OF t ...`), the table's own buffer included.
    Trigger,
}

impl BufferKind {
    /// Lowercase name used in dumps.
    pub fn as_str(self) -> &'static str {
        match self {
            BufferKind::Default => "default",
            BufferKind::Defined => "defined",
            BufferKind::NewShared => "new-shared",
            BufferKind::Shared => "shared",
            BufferKind::Parameter => "parameter",
            BufferKind::Trigger => "trigger",
        }
    }
}

/// The table behind a buffer.
///
/// Two values are equal when they are one table. What one use wrote is not part
/// of the identity, so two uses of one table compare equal.
#[derive(Debug, Clone)]
pub enum Table {
    /// A table of the loaded schema.
    Database {
        /// The name, as written at its definition.
        name: String,
        /// The display name of its database, in a schema of two or more
        /// databases.
        database: Option<String>,
        id: TableId,
        /// The lookup that gave the table. Nothing in single mode reads it.
        key: LookupKey,
        /// A database with no schema file may hold the same name.
        no_file: bool,
    },
    /// A name that more than one table answers, which the compiler refuses.
    /// Only a schema of two or more databases gives one.
    Ambiguous {
        /// The name, as the code writes it.
        name: String,
        /// The tables, in connection order.
        candidates: Candidates<TableId>,
        key: LookupKey,
    },
    /// A name whose table is a database table that oxabl cannot name. Only a
    /// schema of two or more databases gives one.
    NotKnown {
        /// The name, as the code writes it.
        name: String,
        /// The tables it may be, in connection order.
        candidates: Candidates<TableId>,
        reason: NotKnownReason,
        key: LookupKey,
    },
    /// A temp-table of the file, or one a superclass defines (`no_undo` is
    /// then `false`: the index does not give it).
    TempTable { name: String, no_undo: bool },
    /// Neither: the schema is not loaded, or does not have the table. Taken
    /// to be a database table when no schema is loaded.
    Unknown(String),
}

/// What makes two tables one table. The order of the variants is that of
/// [`Table`].
#[derive(PartialEq, Eq, PartialOrd, Ord, Hash)]
enum Identity<'a> {
    Named(&'a str),
    Joined(TableId),
    TempTable(&'a str, bool),
    Unknown(&'a str),
    Ambiguous(Caseless<'a>, &'a [TableId]),
    NotKnown(Caseless<'a>, &'a [TableId]),
}

/// A written name, compared as ABL compares it: without its case. Two uses of
/// one name must be one table, however each writes it.
struct Caseless<'a>(&'a str);

impl Caseless<'_> {
    fn folded(&self) -> impl Iterator<Item = u8> + '_ {
        self.0.bytes().map(|b| b.to_ascii_lowercase())
    }
}

impl PartialEq for Caseless<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.0.eq_ignore_ascii_case(other.0)
    }
}

impl Eq for Caseless<'_> {}

impl PartialOrd for Caseless<'_> {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Caseless<'_> {
    fn cmp(&self, other: &Self) -> Ordering {
        self.folded().cmp(other.folded())
    }
}

impl Hash for Caseless<'_> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        for byte in self.folded() {
            state.write_u8(byte);
        }
        // No name holds this byte, so no name is the start of another.
        state.write_u8(0xff);
    }
}

impl Table {
    fn identity(&self) -> Identity<'_> {
        match self {
            // A schema of one database keeps the order of the names.
            Table::Database {
                name,
                database: None,
                ..
            } => Identity::Named(name),
            Table::Database { id, .. } => Identity::Joined(*id),
            Table::Ambiguous {
                name, candidates, ..
            } => Identity::Ambiguous(Caseless(name), candidates),
            Table::NotKnown {
                name, candidates, ..
            } => Identity::NotKnown(Caseless(name), candidates),
            Table::TempTable { name, no_undo } => Identity::TempTable(name, *no_undo),
            Table::Unknown(name) => Identity::Unknown(name),
        }
    }
}

impl PartialEq for Table {
    fn eq(&self, other: &Self) -> bool {
        self.identity() == other.identity()
    }
}

impl Eq for Table {}

impl PartialOrd for Table {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Table {
    fn cmp(&self, other: &Self) -> Ordering {
        self.identity().cmp(&other.identity())
    }
}

impl Hash for Table {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.identity().hash(state);
    }
}

impl Table {
    /// The table name, as written at its definition.
    pub fn name(&self) -> &str {
        match self {
            Table::Database { name, .. }
            | Table::Ambiguous { name, .. }
            | Table::NotKnown { name, .. } => name,
            Table::Unknown(n) => n,
            Table::TempTable { name, .. } => name,
        }
    }

    /// The name of a database table as output writes it: `db.name` in a
    /// schema of two or more databases. `None` for any other table.
    pub fn qualified_name(&self) -> Option<Cow<'_, str>> {
        match self {
            Table::Database {
                name,
                database: None,
                ..
            } => Some(Cow::Borrowed(name)),
            Table::Database {
                name,
                database: Some(database),
                ..
            } => Some(Cow::Owned(format!("{database}.{name}"))),
            _ => None,
        }
    }

    /// Whether the table is one of the loaded schema.
    pub fn is_database(&self) -> bool {
        matches!(self, Table::Database { .. })
    }

    /// Whether the table is a temp-table.
    pub fn is_temp_table(&self) -> bool {
        matches!(self, Table::TempTable { .. })
    }
}

/// What an inherited record member is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InheritedKind {
    TempTable,
    Buffer,
}

/// The table an inherited record stands for in the subclass.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum InheritedTable {
    /// A temp-table, by its name. Whether it is `NO-UNDO` is not known here:
    /// the buffer reports `false`.
    TempTable(String),
    /// A table of the schema, by the name the superclass wrote.
    Named(String),
    /// A table the subclass cannot name, such as a `PRIVATE` temp-table of the
    /// superclass: the answer is Unknown, whatever the schema holds.
    Unknown(String),
}

/// A buffer or temp-table a class inherits from a superclass, by the folded
/// name a subclass writes for it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InheritedRecord {
    pub name: String,
    pub kind: InheritedKind,
    pub table: InheritedTable,
}

/// The buffers and temp-tables a class inherits. A name the file does not
/// define resolves to one of these before it resolves to a table of the
/// schema. The default is a class that inherits nothing.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Inherited {
    pub records: Vec<InheritedRecord>,
    /// A superclass the analysis could not read may define any other name: a
    /// name the file does not define, and no record here has, is an Unknown
    /// table, not a table of the schema.
    pub opaque: bool,
}

/// How a scope comes about.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ScopeKind {
    /// `DO FOR b` or `REPEAT FOR b`.
    Strong,
    /// A record phrase of a `FOR` block (or a `PRESELECT` phrase).
    Weak,
    /// Free references, scoped to the nearest block with record scoping.
    Free,
    /// Free references whose scope encloses another scope of the buffer
    /// (absorbed), or that come from another unit than the buffer's owner.
    Raised,
}

impl ScopeKind {
    /// Lowercase name used in dumps.
    pub fn as_str(self) -> &'static str {
        match self {
            ScopeKind::Strong => "strong",
            ScopeKind::Weak => "weak",
            ScopeKind::Free => "free",
            ScopeKind::Raised => "raised",
        }
    }
}

/// One scope of a buffer: the block whose lifetime is the record's.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Scope {
    pub unit: UnitId,
    pub block: BlockId,
    pub kind: ScopeKind,
    /// The reference that holds the scope at this block: the `DO FOR` or
    /// `FOR` phrase, else the first free reference whose own scope is this
    /// block. For a raised scope, the reference that raised it.
    pub at: Span,
    /// The other scopes it absorbed (raised weak scopes, deeper free scopes).
    pub absorbed: Vec<Span>,
    /// References that belong to the scope.
    pub references: u32,
}

/// Why an answer is Unknown. The model never guesses (the plan's opaque rule).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum UnknownReason {
    /// Two scopes of the buffer conflict (a compile error as far as known):
    /// the reading of the references is wrong somewhere.
    Conflict,
    /// An unqualified field matches two buffers.
    AmbiguousField,
    /// An include that was not expanded may reference anything.
    UnexpandedInclude,
    /// A statement the parser skips, of a form the model does not know,
    /// names a database buffer.
    SkippedStatement,
    /// A dynamic buffer method may update a record the compiler cannot see.
    DynamicBuffer,
    /// No schema is loaded, so an unqualified name may be a field.
    NoSchema,
    /// The schema does not have the table, so its fields are not known.
    UnknownTable,
    /// The name may be a table of the schema that the file cannot show: an
    /// abbreviation of two tables, a name an unread include or class can
    /// define. A use of it may be a use of a table of the schema.
    UnplacedTable,
    /// A `GET` without a lock phrase takes the lock its query was opened
    /// with, and the file opens it nowhere before.
    QueryLock,
    /// A call the file does not show gets the buffer (a `BUFFER b`
    /// argument, or a shared buffer) and may change its record.
    Callee,
    /// A write to the buffer in another routine of the scope: whether it runs
    /// after the read depends on when the routine is called.
    UnitOrder,
    /// The parser recovered from an error, so statements may be missing.
    RecoveredParse,
    /// The file has more references than the work budget allows.
    TooComplex,
}

impl UnknownReason {
    /// Kebab-case name used in dumps and reports.
    pub fn as_str(self) -> &'static str {
        match self {
            UnknownReason::Conflict => "conflict",
            UnknownReason::AmbiguousField => "ambiguous-field",
            UnknownReason::UnexpandedInclude => "unexpanded-include",
            UnknownReason::SkippedStatement => "skipped-statement",
            UnknownReason::DynamicBuffer => "dynamic-buffer",
            UnknownReason::NoSchema => "no-schema",
            UnknownReason::UnknownTable => "unknown-table",
            UnknownReason::UnplacedTable => "unplaced-table",
            UnknownReason::QueryLock => "query-lock",
            UnknownReason::Callee => "callee",
            UnknownReason::UnitOrder => "unit-order",
            UnknownReason::RecoveredParse => "recovered-parse",
            UnknownReason::TooComplex => "too-complex",
        }
    }
}

/// An Unknown reason with the place that caused it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Unknown {
    pub reason: UnknownReason,
    pub at: Span,
}

/// A buffer and its scopes.
#[derive(Debug, Clone)]
pub struct Buffer {
    pub id: BufferId,
    /// The name as defined (a default buffer: as first written).
    pub name: String,
    pub kind: BufferKind,
    pub table: Table,
    /// The unit that owns the buffer: the defining unit, or the main block
    /// for a default buffer of a database table.
    pub owner: UnitId,
    /// The definition, if the file has one.
    pub defined: Option<Span>,
    /// The scopes the references give, in source order. The answer only when
    /// [`unknown`](Self::unknown) is empty; see [`Buffer::scopes`].
    pub seen: Vec<Scope>,
    /// Why the scopes are not known. Empty when they are.
    pub unknown: Vec<Unknown>,
    /// References to the buffer, all kinds.
    pub references: u32,
    /// The table is a table of the schema that an unread superclass may define
    /// a record of the same name for: a use of the buffer is a use of the
    /// table only if no such record exists.
    pub unread: bool,
}

// A file keeps one for each buffer.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Buffer>() <= 192);

impl Buffer {
    /// The buffer as output names it. In a schema of two or more databases two
    /// default buffers can share a name, so one is written with its database.
    pub fn label(&self) -> Cow<'_, str> {
        match (self.kind, &self.table) {
            (
                BufferKind::Default,
                table @ Table::Database {
                    database: Some(_), ..
                },
            ) => table.qualified_name().unwrap_or(Cow::Borrowed(&self.name)),
            _ => Cow::Borrowed(&self.name),
        }
    }

    /// The scopes, or `None` when they are Unknown or belong to another
    /// procedure ([`Buffer::is_external`]).
    pub fn scopes(&self) -> Option<&[Scope]> {
        (self.unknown.is_empty() && !self.is_external()).then_some(self.seen.as_slice())
    }

    /// The record and its scope belong to the caller or producer: a buffer
    /// parameter, a trigger buffer or a `SHARED` buffer.
    pub fn is_external(&self) -> bool {
        matches!(
            self.kind,
            BufferKind::Shared | BufferKind::Parameter | BufferKind::Trigger
        )
    }
}

// The size of a reference is locked: the unit has one for each record or field
// it names. The check runs on 64-bit targets only. Raise the bound only on
// purpose.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Reference>() <= 32);

/// One reference to a buffer, resolved: a buffer position (`FIND b`,
/// `CREATE b`), a buffer name in an expression (`AVAILABLE b`), or a field.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Reference {
    pub buffer: BufferId,
    pub unit: UnitId,
    /// The block the reference belongs to (a header reference to one of the
    /// block's own buffers belongs to the block, else to the block around it).
    pub block: BlockId,
    pub at: Span,
    /// A field of the buffer (`b.f`, `db.t.f`, or an unqualified field),
    /// not the buffer itself.
    pub field: bool,
    /// The reference writes: an assignment target, `CREATE b`, `DELETE b`, ...
    pub write: Option<UpdateKind>,
    /// `BUFFER b` passed to a call, which may change the record.
    pub passed: bool,
    /// In a statement of a form the model does not know, which may change
    /// the record (of a temp-table too).
    pub opaque: bool,
    /// The statement of a reference found in a statement's tokens (a field, a
    /// buffer name in an expression); `None` for a name in a record phrase.
    pub stmt: Option<NodeId>,
}

/// What makes a block a transaction block implicitly.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum UpdateKind {
    Create,
    Delete,
    /// An assignment to a field.
    Assign,
    /// `BUFFER-COPY ... TO b`.
    BufferCopy,
    /// `UPDATE`, `SET`, `INSERT` or `IMPORT` naming a field or buffer.
    Input,
    /// `FIND`, `FOR`, `GET` with `EXCLUSIVE-LOCK`.
    ExclusiveRead,
}

impl UpdateKind {
    /// Lowercase name used in dumps.
    pub fn as_str(self) -> &'static str {
        match self {
            UpdateKind::Create => "create",
            UpdateKind::Delete => "delete",
            UpdateKind::Assign => "assign",
            UpdateKind::BufferCopy => "buffer-copy",
            UpdateKind::Input => "input",
            UpdateKind::ExclusiveRead => "exclusive-lock",
        }
    }
}

/// A database update that a block holds directly.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Update {
    pub kind: UpdateKind,
    pub at: Span,
    pub buffer: Option<BufferId>,
}

/// A database update with the unit and block whose statement holds it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BlockUpdate {
    pub unit: UnitId,
    pub block: BlockId,
    pub update: Update,
}

/// Something that may update the database, with the unit and block whose
/// statement holds it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BlockUnknown {
    pub unit: UnitId,
    pub block: BlockId,
    pub unknown: Unknown,
}

/// Whether a block is a transaction block, and why.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TxKind {
    /// Not a transaction block.
    None,
    /// The `TRANSACTION` keyword.
    Explicit,
    /// The first database update or `EXCLUSIVE-LOCK` read the block holds
    /// directly.
    Implicit(Update),
    /// Not a transaction block as far as the model sees, but something it
    /// cannot see might make it one.
    Unknown(Unknown),
}

impl TxKind {
    /// Whether the block is a transaction block (explicit or implicit).
    pub fn is_transaction(&self) -> bool {
        matches!(self, TxKind::Explicit | TxKind::Implicit(_))
    }
}

/// The transaction facts of one block.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Transaction {
    pub kind: TxKind,
    /// The closest enclosing transaction block of the same unit: this block
    /// is then a sub-transaction when it is a transaction block.
    pub within: Option<BlockId>,
}

/// One ABL block with its scopes and transaction facts.
#[derive(Debug, Clone)]
pub struct BlockScopes {
    pub id: BlockId,
    pub kind: BlockKind,
    pub stmt: NodeId,
    pub span: Span,
    pub parent: Option<BlockId>,
    pub label: Option<String>,
    /// The block may be a transaction block: a routine, `FOR`, `REPEAT`, or
    /// a `DO` with `TRANSACTION` or an `ON ERROR`/`ON ENDKEY` phrase.
    pub transaction_capable: bool,
    pub transaction: Transaction,
    /// The buffers scoped to this block (known scopes only), in id order.
    pub buffers: Vec<BufferId>,
}

/// One unit with its blocks.
#[derive(Debug, Clone)]
pub struct UnitScopes {
    pub unit: UnitId,
    pub kind: UnitKind,
    pub name: Option<String>,
    pub span: Span,
    pub parent: Option<UnitId>,
    /// Every block of the unit, indexed by [`BlockId`].
    pub blocks: Vec<BlockScopes>,
}

impl UnitScopes {
    /// One block.
    pub fn block(&self, id: BlockId) -> &BlockScopes {
        &self.blocks[id.index()]
    }
}

/// A lock mode.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum LockMode {
    NoLock,
    ShareLock,
    ExclusiveLock,
}

impl LockMode {
    /// Lowercase name used in dumps.
    pub fn as_str(self) -> &'static str {
        match self {
            LockMode::NoLock => "no-lock",
            LockMode::ShareLock => "share-lock",
            LockMode::ExclusiveLock => "exclusive-lock",
        }
    }
}

/// The lock a record read takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Lock {
    /// Written in the statement.
    Explicit(LockMode),
    /// No lock phrase: `SHARE-LOCK`.
    Default,
    /// A temp-table record: no lock.
    TempTable,
    /// The phrase cannot be read.
    Unknown(UnknownReason),
}

impl Lock {
    /// The lock the read takes, when known; `None` for a temp-table.
    pub fn effective(&self) -> Option<LockMode> {
        match self {
            Lock::Explicit(m) => Some(*m),
            Lock::Default => Some(LockMode::ShareLock),
            Lock::TempTable | Lock::Unknown(_) => None,
        }
    }
}

/// The statement form of a record read.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ReadKind {
    Find,
    /// A record phrase of a `FOR` block.
    For,
    /// A `PRESELECT` phrase of a `DO` or `REPEAT` header.
    Preselect,
    CanFind,
    /// A record phrase of `OPEN QUERY`.
    OpenQuery,
    /// `GET`, for each buffer of the query. Without a lock phrase it takes
    /// the lock of the `OPEN QUERY` before it.
    Get,
}

impl ReadKind {
    /// Lowercase name used in dumps.
    pub fn as_str(self) -> &'static str {
        match self {
            ReadKind::Find => "find",
            ReadKind::For => "for",
            ReadKind::Preselect => "preselect",
            ReadKind::CanFind => "can-find",
            ReadKind::OpenQuery => "open-query",
            ReadKind::Get => "get",
        }
    }
}

/// One record read and its lock.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RecordRead {
    pub unit: UnitId,
    /// The block the statement is in (for a `FOR` phrase, the `FOR` block).
    pub block: BlockId,
    pub stmt: NodeId,
    pub kind: ReadKind,
    /// The buffer name as written.
    pub name: String,
    /// The buffer read into; `None` when it does not resolve. A `CAN-FIND`
    /// names the table, and reads with a buffer of its own.
    pub buffer: Option<BufferId>,
    /// The table read: the buffer's, or for a `CAN-FIND` the table its name
    /// resolves to.
    pub table: Table,
    pub at: Span,
    pub lock: Lock,
    /// Whether the record may be changed after the read in the same scope:
    /// later in the text, or anywhere in an iterating block of the scope that
    /// holds the read. A `SHARE-LOCK` is then upgraded, and `NO-LOCK` is no
    /// safe fix.
    pub written: Written,
    /// The statement's start up to where a lock phrase goes: the last byte of
    /// the span is where a fix writes ` NO-LOCK`. `None` when the place is not
    /// known, for a `GET`, or when text the file does not show may stand
    /// there.
    pub phrase: Option<Span>,
    /// The table may be a record that an unread superclass defines instead
    /// (see [`Buffer::unread`]).
    pub unread: bool,
    /// The table is an unknown name that a table of the schema may stand for:
    /// the name is the start of a table name, or a definition that the file
    /// does not show (an unread superclass, the includer of a fragment) may
    /// bind it to one. A search of it may be a search of a table, so it is a
    /// gap in the usage and not a table that no search can reach.
    pub unplaced: bool,
}

// A file keeps one for each read of a record.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<RecordRead>() <= 160);

/// Whether a write to a record read's buffer may run after the read, in its
/// scope.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Written {
    No,
    Yes,
    /// A call may write it ([`UnknownReason::Callee`]), a statement the model
    /// does not read may ([`UnknownReason::SkippedStatement`]), or another
    /// routine of the scope writes it ([`UnknownReason::UnitOrder`]).
    Unknown(UnknownReason),
}

#[cfg(test)]
mod tests {
    use oxabl_schema::{DatabaseScope, Lookup, fold_atom};

    use super::*;

    /// A `Database` value of the table `written`, as a use of `written` gives it.
    fn table(written: &str, name: &str, database: Option<&str>) -> Table {
        let df = "ADD TABLE \"acct\"\nADD TABLE \"other\"\n";
        let schema = oxabl_schema::test_support::schema_from_df(df);
        let answer = schema.lookup_table(&fold_atom(written), DatabaseScope::Any);
        let Lookup::One(id) = answer.lookup else {
            panic!("{answer:?}")
        };
        Table::Database {
            name: name.to_string(),
            database: database.map(str::to_string),
            id,
            key: answer.key,
            no_file: written != name,
        }
    }

    #[test]
    fn what_a_use_wrote_is_no_part_of_a_table() {
        for database in [None, Some("dba")] {
            let exact = table("acct", "acct", database);
            let abbreviated = table("acc", "acct", database);
            assert_eq!(exact, abbreviated);
            assert_eq!(exact.cmp(&abbreviated), Ordering::Equal);
            let mut set = std::collections::HashSet::new();
            set.insert(exact);
            set.insert(abbreviated);
            assert_eq!(set.len(), 1);
        }
    }

    #[test]
    fn two_tables_of_one_name_are_two_only_in_two_databases() {
        // One database: the name decides, as the order of its output does.
        assert_eq!(table("acct", "t", None), table("other", "t", None));
        // Two or more: the id decides.
        assert_ne!(
            table("acct", "t", Some("a")),
            table("other", "t", Some("b"))
        );
    }

    /// The values of multi mode that name no one table, with the candidates of
    /// `names`.
    fn unnamed(written: &str, names: &[&str]) -> [Table; 2] {
        let df = "ADD TABLE \"acct\"\nADD TABLE \"other\"\n";
        let schema = oxabl_schema::test_support::schema_from_df(df);
        let key = schema
            .lookup_table(&fold_atom(written), DatabaseScope::Any)
            .key;
        let candidates: Candidates<TableId> = names
            .iter()
            .map(|n| {
                let answer = schema.lookup_table(&fold_atom(n), DatabaseScope::Any);
                let Lookup::One(id) = answer.lookup else {
                    panic!("{answer:?}")
                };
                id
            })
            .collect();
        [
            Table::Ambiguous {
                name: written.to_string(),
                candidates: candidates.clone(),
                key: key.clone(),
            },
            Table::NotKnown {
                name: written.to_string(),
                candidates,
                reason: NotKnownReason::Binding,
                key,
            },
        ]
    }

    #[test]
    fn a_table_with_no_one_answer_is_its_name_and_its_candidates() {
        let [ambiguous, not_known] = unnamed("acct", &["acct", "other"]);
        let [ambiguous_again, not_known_again] = unnamed("ACCT", &["acct", "other"]);
        assert_eq!(ambiguous, ambiguous_again);
        assert_eq!(not_known, not_known_again);
        let set: std::collections::HashSet<Table> = [
            ambiguous.clone(),
            ambiguous_again,
            not_known.clone(),
            not_known_again,
        ]
        .into_iter()
        .collect();
        assert_eq!(set.len(), 2);
        assert_ne!(ambiguous, not_known);
        assert_ne!(ambiguous, Table::Unknown("acct".to_string()));
        assert_ne!(ambiguous, unnamed("acct", &["acct"])[0]);
        assert_ne!(not_known, unnamed("other", &["acct", "other"])[1]);
    }
}
