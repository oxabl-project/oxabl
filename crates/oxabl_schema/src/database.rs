//! The names of a schema of more than one database, and the answers of its
//! lookups (`docs/design/multi-database.md`, "The model").

use oxabl_common::FileId;
use oxabl_lexer::oxabl_atom::OxablAtom;
use smallvec::SmallVec;

use crate::schema::{SequenceId, TableId};

/// The databases that OpenEdge connects to one session.
pub const DATABASES_MAX: usize = 240;

/// `false` in the browser build, which has one name space: it leaves out the code of two or more
/// databases.
pub const MULTI_DATABASE_BUILD: bool = !cfg!(all(target_family = "wasm", target_os = "unknown"));

/// The most candidates that one answer lists. An answer past it says so.
pub const CANDIDATES_MAX: usize = 16;

/// The position of a database in the connection order. Single mode has one
/// database, number 0.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct DatabaseId(u8);

const _: () = assert!(DATABASES_MAX <= u8::MAX as usize + 1);

impl DatabaseId {
    /// The database that is connected first.
    pub const FIRST: DatabaseId = DatabaseId(0);

    #[inline]
    pub const fn new(position: u8) -> Self {
        DatabaseId(position)
    }

    #[inline]
    pub const fn index(self) -> usize {
        self.0 as usize
    }

    #[inline]
    pub(crate) const fn raw(self) -> u8 {
        self.0
    }

    /// The database at `at` of a list of at most [`DATABASES_MAX`].
    #[inline]
    pub(crate) fn at(at: usize) -> Self {
        assert!(at < DATABASES_MAX);
        DatabaseId(u8::try_from(at).unwrap_or(u8::MAX))
    }
}

/// One database of a schema.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct Database {
    /// The folded logical name. `None` for the one database of single mode.
    pub name: Option<OxablAtom>,
    /// The logical name as the configuration writes it. Empty in single mode.
    pub display_name: String,
    /// The schema files of the database, in load order.
    pub files: Vec<FileId>,
    /// A database with no file is connected and its content is not known.
    pub has_files: bool,
}

/// The databases that a lookup reaches.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DatabaseScope {
    /// An unqualified name.
    Any,
    /// A name that a database, an alias or `DICTDB` qualifies.
    In(DatabaseId),
}

/// The objects that a lookup could not decide between, in connection order.
pub type Candidates<Id> = SmallVec<[Id; 2]>;

/// What a name is in the schema.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Lookup<Id> {
    One(Id),
    /// The compiler refuses the name (425, 3589).
    Ambiguous {
        candidates: Candidates<Id>,
        /// There are more than [`CANDIDATES_MAX`].
        truncated: bool,
    },
    /// The compiler's answer is not decided.
    NotKnown {
        candidates: Candidates<Id>,
        truncated: bool,
        reason: NotKnownReason,
    },
    None,
}

pub type TableLookup = Lookup<TableId>;
pub type SequenceLookup = Lookup<SequenceId>;

/// The answer of one lookup, with the key that a schema change reaches it by.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LookupAnswer<Id> {
    pub lookup: Lookup<Id>,
    /// A database with no schema file could hold the name, so the answer is
    /// that of the known databases only.
    pub no_file: bool,
    pub key: LookupKey,
}

pub type TableAnswer = LookupAnswer<TableId>;
pub type SequenceAnswer = LookupAnswer<SequenceId>;

/// Why oxabl cannot give the compiler's answer for a name. A consumer matches
/// it with no `_` arm, so that a new reason does not compile until each
/// consumer places it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum NotKnownReason {
    UnknownQualifier,
    NoFileQualifier,
    NoFile,
    Binding,
    Fragment,
    UnreadBase,
    MetaschemaAbbreviation,
    TooManyCandidates,
    FieldPositionAbbreviation,
    UnknownSequenceDatabase,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LookupSpace {
    Table,
    Sequence,
}

/// The databases of a [`LookupKey`], named by their logical name: a position
/// changes when the list of databases does.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum KeyScope {
    Any,
    In(OxablAtom),
    /// An unqualified name that is built at run time.
    Runtime,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LookupKind {
    Record,
    FieldPosition,
    Runtime,
}

/// How a qualifier that is not a logical name gave its database.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LookupVia {
    DictDb,
    Alias,
}

/// What one name in code asks the schema.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct LookupKey {
    pub space: LookupSpace,
    pub scope: KeyScope,
    /// The folded name, without its qualifier.
    pub written: OxablAtom,
    pub kind: LookupKind,
    pub via: Option<LookupVia>,
}
