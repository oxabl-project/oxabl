use std::cmp::Ordering;
use std::path::{Path, PathBuf};

use oxabl_common::test_hooks::refuse_multi;
use oxabl_common::{FileId, FileSpan};
use oxabl_lexer::oxabl_atom::OxablAtom;
use rustc_hash::FxHashMap;

use crate::atom::fold_atom;
use crate::database::{Database, DatabaseId};
use crate::layout::{DatabaseFile, SchemaLayoutKey};

mod codec;
mod multi;

pub(crate) use multi::Multi;

/// Monotonic identifier for a `Schema` snapshot.
///
/// Semantic-layer results tagged with a `SchemaRevision` become stale after a
/// reload. Constructed only by `Schema` — external callers receive opaque
/// values for comparison and display.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SchemaRevision(u32);

impl SchemaRevision {
    pub(crate) const fn new(value: u32) -> Self {
        SchemaRevision(value)
    }

    pub(crate) fn bump(self) -> Self {
        debug_assert!(self.0 < u32::MAX, "SchemaRevision wraparound");
        SchemaRevision(self.0.saturating_add(1))
    }

    /// Stable integer for serialization and display. Do not fabricate.
    pub fn raw(self) -> u32 {
        self.0
    }
}

/// A position in a list of the schema, which the load keeps far below `u32::MAX`.
#[inline]
pub(crate) fn position(at: usize) -> u32 {
    assert!(u32::try_from(at).is_ok());
    u32::try_from(at).unwrap_or(u32::MAX)
}

/// Dense identifier for a `Table` within a single `Schema`. Values are stable
/// within one `Schema` but must not be shared across `SchemaRevision`s.
///
/// The top bit distinguishes the two arenas an id can address: the schema's
/// own tables, and the shared built-in OpenEdge metaschema catalog. That is
/// what lets a `Schema` expose the catalog without copying it — see
/// [`Schema::enable_metaschema`]. Both kinds resolve through
/// [`Schema::get_by_id`], so a holder of a `TableId` never needs to know
/// which it has.
///
/// A built-in id also holds its database: each database has the catalog, and
/// the ids of one catalog table in two databases differ.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TableId(u32);

impl TableId {
    /// Marks an id as addressing the built-in metaschema rather than the
    /// schema's own arena. Table counts are capped far below this
    /// (`LOAD_TABLE_CAP`), so the bit is never needed for an index.
    const BUILTIN: u32 = 1 << 31;

    #[inline]
    pub const fn new(value: u32) -> Self {
        TableId(value)
    }

    #[inline]
    pub const fn raw(self) -> u32 {
        self.0
    }

    /// The bits of a built-in id that hold its database: bits 23 to 30.
    const DATABASE_SHIFT: u32 = 23;
    const DATABASE: u32 = 0xff << Self::DATABASE_SHIFT;

    #[inline]
    const fn builtin(index: u32, database: DatabaseId) -> Self {
        // The three parts share no bit, so the sum sets each of them.
        TableId(index + Self::BUILTIN + ((database.index() as u32) << Self::DATABASE_SHIFT))
    }

    /// The database bits of a built-in id. The database of any table of a
    /// schema is [`Schema::database_of`].
    #[inline]
    pub const fn database(self) -> DatabaseId {
        DatabaseId::new(((self.0 & Self::DATABASE) >> Self::DATABASE_SHIFT) as u8)
    }

    /// Whether the table is one of the metaschema that oxabl has built in.
    #[inline]
    pub const fn is_builtin(self) -> bool {
        self.0 & Self::BUILTIN != 0
    }

    /// Position within whichever arena this id addresses.
    #[inline]
    const fn index(self) -> usize {
        if self.is_builtin() {
            (self.0 & !Self::BUILTIN & !Self::DATABASE) as usize
        } else {
            self.0 as usize
        }
    }
}

// The catalog is parsed at run time, so the bound here is by the bytes of its
// file: each of its tables takes more than one.
const _: () = assert!(crate::metaschema::METASCHEMA_DF.len() < 1 << TableId::DATABASE_SHIFT);

/// Dense identifier of a sequence: its position in the one arena of a
/// `Schema`, whatever its database.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SequenceId(u32);

impl SequenceId {
    #[inline]
    pub const fn new(value: u32) -> Self {
        SequenceId(value)
    }

    #[inline]
    const fn index(self) -> usize {
        self.0 as usize
    }
}

/// Primitive `.df` field data type.
///
/// Non-standard or unrecognised type spellings round-trip under `Unknown` so
/// that `.df` format drift never hard-errors the loader. `Error` is produced
/// only by the loader when two merged `.df` files disagree on a field type
/// (`SCHEMA0012`) — downstream consumers treat an `Error`-typed field as
/// poisoned.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum SchemaType {
    Integer,
    Int64,
    Decimal,
    Character,
    Longchar,
    Logical,
    Date,
    Datetime,
    DatetimeTz,
    Handle,
    Raw,
    Recid,
    Rowid,
    Blob,
    Clob,
    Unknown(OxablAtom),
    Error,
}

// Each field holds one inline.
const _: () = assert!(std::mem::size_of::<SchemaType>() <= 16);

impl SchemaType {
    /// Classify a `.df` `AS <type>` token. ASCII case-insensitive; unknown
    /// spellings round-trip as `Unknown`.
    pub fn classify(token: &str) -> Self {
        const KNOWN: [(&str, SchemaType); 15] = [
            ("integer", SchemaType::Integer),
            ("int64", SchemaType::Int64),
            ("decimal", SchemaType::Decimal),
            ("character", SchemaType::Character),
            ("longchar", SchemaType::Longchar),
            ("logical", SchemaType::Logical),
            ("date", SchemaType::Date),
            ("datetime", SchemaType::Datetime),
            ("datetime-tz", SchemaType::DatetimeTz),
            ("handle", SchemaType::Handle),
            ("raw", SchemaType::Raw),
            ("recid", SchemaType::Recid),
            ("rowid", SchemaType::Rowid),
            ("blob", SchemaType::Blob),
            ("clob", SchemaType::Clob),
        ];
        KNOWN
            .iter()
            .find(|(name, _)| token.eq_ignore_ascii_case(name))
            .map_or_else(
                || SchemaType::Unknown(fold_atom(token)),
                |(_, ty)| ty.clone(),
            )
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Field {
    pub name: OxablAtom,
    pub display_name: String,
    pub data_type: SchemaType,
    pub extent: Option<u32>,
    pub mandatory: bool,
    pub case_sensitive: bool,
    pub format: Option<String>,
    pub label: Option<String>,
    pub initial: Option<String>,
    pub description: Option<String>,
    pub decimals: Option<u32>,
    pub position: Option<u32>,
    pub order: Option<u32>,
    pub max_width: Option<u32>,
    pub help: Option<String>,
    pub valexp: Option<String>,
    pub valmsg: Option<String>,
    pub column_label: Option<String>,
    /// The attributes that few fields set (triggers, LOB and `-SA` values),
    /// boxed so that a schema of many fields does not pay for them.
    pub details: Option<Box<FieldDetails>>,
    /// Round-tripped unknown or rarely-used attributes. Preserves their raw
    /// textual representation; the loader never fails on drift.
    pub extras: Vec<(OxablAtom, String)>,
    pub source: FileSpan,
}

// A schema can hold 80,000 fields: an attribute that few fields set goes in
// `FieldDetails`, behind one pointer, and this bound says when one does not.
const _: () = assert!(std::mem::size_of::<Field>() <= 328);

/// A schema trigger of a table (`TABLE-TRIGGER`) or a field (`FIELD-TRIGGER`).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Trigger {
    /// The event as the `.df` spells it (`CREATE`, `ASSIGN`, ...).
    pub event: String,
    /// The trigger procedure. `None` for a trigger that names none.
    pub procedure: Option<String>,
    /// `OVERRIDE` is true and `NO-OVERRIDE` is false. A trigger that writes
    /// neither is false.
    pub overridable: bool,
    /// The CRC the `.df` gives. `CRC "?"` is `None`.
    pub crc: Option<String>,
}

// A schema keeps one for each trigger.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Trigger>() <= 80);

/// The attributes of a field that few fields set.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct FieldDetails {
    pub triggers: Vec<Trigger>,
    pub lob_area: Option<String>,
    pub lob_bytes: Option<u64>,
    /// The `LOB-SIZE` text (`100M`). `?` is `None`.
    pub lob_size: Option<String>,
    pub clob_codepage: Option<String>,
    pub clob_collation: Option<String>,
    pub clob_type: Option<u32>,
    pub label_sa: Option<String>,
    pub column_label_sa: Option<String>,
    pub format_sa: Option<String>,
    pub initial_sa: Option<String>,
    pub help_sa: Option<String>,
    pub valmsg_sa: Option<String>,
}

// A field that sets a rare attribute allocates one.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<FieldDetails>() <= 288);

impl Field {
    /// A field that sets no attribute.
    pub fn new(name: impl Into<String>, data_type: SchemaType, source: FileSpan) -> Self {
        let display_name = name.into();
        Field {
            name: fold_atom(&display_name),
            display_name,
            data_type,
            extent: None,
            mandatory: false,
            case_sensitive: false,
            format: None,
            label: None,
            initial: None,
            description: None,
            decimals: None,
            position: None,
            order: None,
            max_width: None,
            help: None,
            valexp: None,
            valmsg: None,
            column_label: None,
            details: None,
            extras: Vec::new(),
            source,
        }
    }

    /// The triggers of the field, in file order.
    pub fn triggers(&self) -> &[Trigger] {
        self.details.as_ref().map_or(&[], |d| &d.triggers)
    }
}

impl Field {
    /// The `extras` key that marks an `INITIAL "?"`: a string, not the unknown value.
    pub const INITIAL_QUOTED: &'static str = "INITIAL-QUOTED";

    /// The `MAX-WIDTH` that the database holds: a loaded `SQL-WIDTH` replaces
    /// it (step PR01), and the model keeps that attribute as an extra. The
    /// diff and the `UPDATE` of a delta read this, not `max_width`, so that a
    /// change of width has one value in both.
    pub fn stored_max_width(&self) -> Option<u32> {
        self.extras
            .iter()
            .rev()
            .find(|(key, _)| key.as_str() == "sql-width")
            .and_then(|(_, value)| value.trim().parse::<u32>().ok())
            .or(self.max_width)
    }

    /// Whether the field starts at the unknown value `?`: its `INITIAL` is the
    /// bare `?` that a `.df` writes for it, not a string.
    pub fn initial_is_unknown(&self) -> bool {
        self.initial.as_deref() == Some("?")
            && !self
                .extras
                .iter()
                .any(|(k, _)| *k == fold_atom(Self::INITIAL_QUOTED))
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct IndexField {
    pub name: OxablAtom,
    pub display_name: String,
    pub ascending: bool,
    pub abbreviated: bool,
    pub unsorted: bool,
}

// A schema keeps one for each component of each index.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<IndexField>() <= 40);

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Index {
    pub name: OxablAtom,
    pub display_name: String,
    pub unique: bool,
    pub primary: bool,
    pub word: bool,
    pub inactive: bool,
    /// `IS-LOCAL`: a local index of a partitioned table.
    pub is_local: bool,
    pub area: Option<String>,
    pub description: Option<String>,
    pub fields: Vec<IndexField>,
    pub source: FileSpan,
}

// A schema keeps one for each index.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Index>() <= 128);

impl Index {
    /// An index with no field and no flag.
    pub fn new(name: impl Into<String>, source: FileSpan) -> Self {
        let display_name = name.into();
        Index {
            name: fold_atom(&display_name),
            display_name,
            unique: false,
            primary: false,
            word: false,
            inactive: false,
            is_local: false,
            area: None,
            description: None,
            fields: Vec::new(),
            source,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Table {
    pub name: OxablAtom,
    pub display_name: String,
    pub fields: Vec<Field>,
    pub indexes: Vec<Index>,
    pub area: Option<String>,
    pub description: Option<String>,
    pub dump_name: Option<String>,
    pub frozen: bool,
    pub hidden: bool,
    pub label: Option<String>,
    pub valexp: Option<String>,
    pub valmsg: Option<String>,
    pub triggers: Vec<Trigger>,
    pub category: Option<String>,
    pub multitenant: bool,
    pub keep_default_area: bool,
    pub buffer_pool: Option<String>,
    /// `ENCRYPTION yes` or `no`. `None` when the `.df` does not say.
    pub encryption: Option<bool>,
    pub cipher_name: Option<String>,
    /// The database that holds the table. A catalog table is in each one, so
    /// this is not read for it.
    pub database: DatabaseId,
    pub source: FileSpan,
}

// A schema keeps one for each table.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Table>() <= 344);

impl Table {
    /// A table with no field, no index and no attribute.
    pub fn new(name: impl Into<String>, source: FileSpan) -> Self {
        let display_name = name.into();
        Table {
            name: fold_atom(&display_name),
            display_name,
            fields: Vec::new(),
            indexes: Vec::new(),
            area: None,
            description: None,
            dump_name: None,
            frozen: false,
            hidden: false,
            label: None,
            valexp: None,
            valmsg: None,
            triggers: Vec::new(),
            category: None,
            multitenant: false,
            keep_default_area: false,
            buffer_pool: None,
            encryption: None,
            cipher_name: None,
            database: DatabaseId::FIRST,
            source,
        }
    }
}

/// A database sequence declared by `ADD SEQUENCE`.
///
/// A bound the `.df` writes as `?` (no limit) is `None`.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Sequence {
    pub name: OxablAtom,
    pub display_name: String,
    pub initial: Option<i64>,
    pub increment: Option<i64>,
    pub min_val: Option<i64>,
    pub max_val: Option<i64>,
    pub cycle_on_limit: bool,
    pub database: DatabaseId,
    pub source: FileSpan,
}

// A schema keeps one for each sequence.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Sequence>() <= 112);

/// Outcome of resolving a (possibly abbreviated) field reference against a
/// table. ABL lets a field name be written as an unambiguous leading
/// substring (e.g. `cust-num` for `customer-number`), so a reference either
/// hits exactly one field or, when a prefix matches two or more, is ambiguous
/// and stays unresolved.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FieldResolution<'a> {
    /// Exactly one field matched (by full name or a unique prefix).
    Unique(&'a Field),
    /// A prefix matched two or more fields — not a legal abbreviation.
    Ambiguous,
    /// No field matched, by full name or prefix.
    NotFound,
}

/// The one sort of table ids. An order with a closure of its own would add a copy of the
/// whole sort to each binary, and the browser module has a size budget.
#[inline(never)]
pub(crate) fn sort_table_ids(ids: &mut [TableId], order: &dyn Fn(TableId, TableId) -> Ordering) {
    ids.sort_by(|&a, &b| order(a, b));
}

/// The order in which OpenEdge sorts names: ASCII letters fold to upper case,
/// so `Z` comes before `_x` and `x_y` after `xA`.
pub(crate) fn dump_name_order(a: &str, b: &str) -> std::cmp::Ordering {
    a.bytes()
        .map(|byte| byte.to_ascii_uppercase())
        .cmp(b.bytes().map(|byte| byte.to_ascii_uppercase()))
}

impl Table {
    /// The primary index rules of OpenEdge for the index at `at`, which was
    /// just added: an index that says `PRIMARY` takes it from the others, and
    /// the first index that is not a word index is primary when no index is.
    pub(crate) fn settle_added_index(&mut self, at: usize) {
        if self.indexes[at].primary {
            for (i, index) in self.indexes.iter_mut().enumerate() {
                index.primary = i == at;
            }
        } else if !self.indexes[at].word && self.indexes.iter().all(|index| !index.primary) {
            self.indexes[at].primary = true;
        }
    }

    /// Drop the index at `at`. The first of the others by name that is not a
    /// word index takes the primary flag of a primary index. OpenEdge refuses
    /// to drop the last index that is not a word index: the reason is the
    /// error then.
    pub(crate) fn drop_index(&mut self, at: usize) -> Result<(), &'static str> {
        let dropped = &self.indexes[at];
        let others = |i: &usize| *i != at && !self.indexes[*i].word;
        if !dropped.word && !(0..self.indexes.len()).any(|i| others(&i)) {
            return Err("it is the last index that is not a word index");
        }
        let was_primary = dropped.primary;
        self.indexes.remove(at);
        if was_primary {
            let next = (0..self.indexes.len())
                .filter(|&i| !self.indexes[i].word)
                .min_by(|&a, &b| {
                    dump_name_order(self.indexes[a].name.as_str(), self.indexes[b].name.as_str())
                });
            if let Some(next) = next {
                self.indexes[next].primary = true;
            }
        }
        Ok(())
    }

    /// Make the primary flags what the text of the table says: one primary
    /// index, the last that says so, else the first that is not a word index.
    /// An edit of the text changes a table as one load of it would.
    pub(crate) fn settle_primary(&mut self) {
        let last = self.indexes.iter().rposition(|index| index.primary);
        let first = self.indexes.iter().position(|index| !index.word);
        for (i, index) in self.indexes.iter_mut().enumerate() {
            index.primary = Some(i) == last.or(first);
        }
    }

    /// Case-insensitive lookup of a field within this table.
    pub fn get_field(&self, name: &OxablAtom) -> Option<&Field> {
        self.fields.iter().find(|f| f.name == *name)
    }

    /// `&str` convenience for [`get_field`](Self::get_field): folds `name` to an
    /// atom internally so a consumer can ask `table.field("qty")` without
    /// reaching for [`fold_atom`](crate::fold_atom).
    pub fn field(&self, name: &str) -> Option<&Field> {
        self.get_field(&fold_atom(name))
    }

    /// Resolve a (possibly abbreviated) field reference, ABL-style:
    /// 1. an exact (case-insensitive) match wins — even when the name is also
    ///    a prefix of a longer field;
    /// 2. otherwise a *unique* leading-substring (prefix) match resolves;
    /// 3. a prefix matching two or more fields is `Ambiguous`; no match at all
    ///    is `NotFound`.
    ///
    /// `name` is expected to be case-folded (as [`fold_atom`](crate::fold_atom)
    /// produces), matching how field names are stored, so both the exact and
    /// prefix comparisons are effectively case-insensitive.
    pub fn resolve_field(&self, name: &OxablAtom) -> FieldResolution<'_> {
        if let Some(f) = self.get_field(name) {
            return FieldResolution::Unique(f);
        }
        let prefix = name.as_str();
        let mut it = self.fields.iter().filter(|f| f.name.starts_with(prefix));
        match (it.next(), it.next()) {
            (Some(f), None) => FieldResolution::Unique(f),
            (Some(_), Some(_)) => FieldResolution::Ambiguous,
            _ => FieldResolution::NotFound,
        }
    }

    /// `&str` convenience for [`resolve_field`](Self::resolve_field): folds
    /// `name` to an atom internally, applying the same ABL exact-then-prefix
    /// resolution.
    pub fn resolve_field_by_name(&self, name: &str) -> FieldResolution<'_> {
        self.resolve_field(&fold_atom(name))
    }

    /// Case-insensitive lookup of an index within this table.
    pub fn get_index(&self, name: &OxablAtom) -> Option<&Index> {
        self.indexes.iter().find(|i| i.name == *name)
    }
}

/// In-memory schema populated from one or more `.df` files.
///
/// Tables and sequences are keyed case-insensitively via `OxablAtom`. `TableId` values are
/// dense and stable within a single `Schema`; cross-schema use requires a
/// matching `SchemaRevision`.
#[derive(Debug, Clone)]
pub struct Schema {
    revision: SchemaRevision,
    tables: FxHashMap<OxablAtom, TableId>,
    arena: Vec<Table>,
    /// This schema's own tables, sorted by name, for prefix lookup.
    by_name: Vec<TableId>,
    sequences: Vec<Sequence>,
    sequence_index: FxHashMap<OxablAtom, usize>,
    /// Whether lookups fall through to the built-in OpenEdge metaschema.
    /// Off by default, and turned on by the loader only once a `.df` has
    /// actually contributed tables — see [`Schema::enable_metaschema`].
    metaschema: bool,
    /// The `.df` file behind each [`FileId`] a `source` span carries.
    source_files: Vec<(FileId, PathBuf)>,
    /// The logical database names that the configuration states. `None` leaves
    /// the names of the `.df` files.
    databases: Option<Vec<String>>,
    /// Arena slots of tables a `DROP TABLE` removed, until [`Schema::compact`]
    /// closes them. No name leads to such a slot.
    tombstones: Vec<TableId>,
    /// Positions in `sequences` of dropped sequences, until `compact`.
    dead_sequences: Vec<usize>,
    /// The one database of single mode.
    single: Database,
    /// The databases and name maps of two or more databases. With them,
    /// `tables`, `by_name` and `sequence_index` stay empty, so that a lookup
    /// that reads one database answers `None` for every name.
    multi: Option<Box<multi::Multi>>,
}

impl Schema {
    /// Construct an empty schema. `schema_loaded` in the semantic layer is
    /// driven off `is_empty`, so an empty schema is the equivalent of
    /// "schema absent" and silences schema-dependent diagnostics.
    pub fn empty() -> Self {
        Schema {
            revision: SchemaRevision::new(0),
            tables: FxHashMap::default(),
            arena: Vec::new(),
            by_name: Vec::new(),
            sequences: Vec::new(),
            sequence_index: FxHashMap::default(),
            metaschema: false,
            source_files: Vec::new(),
            databases: None,
            tombstones: Vec::new(),
            dead_sequences: Vec::new(),
            single: Database::default(),
            multi: None,
        }
    }

    /// The bytes of this schema and `diagnostics`, or `None` when they would
    /// not give the same schema back.
    pub(crate) fn encode(&self, diagnostics: &[oxabl_common::Diagnostic]) -> Option<Vec<u8>> {
        // A browser keeps no schema cache, and its module has a size budget.
        if cfg!(target_arch = "wasm32") {
            return None;
        }
        codec::encode(self, diagnostics)
    }

    /// The schema and diagnostics of bytes `encode` made, or `None` for any
    /// other bytes.
    pub(crate) fn decode(bytes: &[u8]) -> Option<(Schema, Vec<oxabl_common::Diagnostic>)> {
        if cfg!(target_arch = "wasm32") {
            return None;
        }
        codec::decode(bytes)
    }

    /// Whether the loader recorded exactly `paths`, in order, as the files of
    /// this schema.
    pub(crate) fn has_sources(&self, paths: &[PathBuf]) -> bool {
        self.source_files.len() == paths.len()
            && self.source_files.iter().zip(paths).enumerate().all(
                |(at, ((file, recorded), path))| file.raw() == at as u32 + 1 && recorded == path,
            )
    }

    /// Whether this is the schema of `layout`, loaded from exactly `files`,
    /// given in the order of their ids.
    pub(crate) fn has_layout(&self, layout: &SchemaLayoutKey, files: &[DatabaseFile]) -> bool {
        layout.matches(self.multi.as_deref())
            && self.source_files.len() == files.len()
            && self
                .source_files
                .iter()
                .zip(files)
                .all(|((id, recorded), file)| *id == file.id && *recorded == file.path)
    }

    /// Feed `state` everything that decides what the schema answers: its tables
    /// and sequences in their order, with the `.df` files they come from, and
    /// whether the metaschema is on. It walks no hash map, so a schema that
    /// the loader parsed and one that the cache gave back feed the same
    /// bytes. The revision is left out: it counts loads.
    pub fn hash_content<H: std::hash::Hasher>(&self, state: &mut H) {
        use std::hash::Hash;
        self.arena.hash(state);
        self.sequences.hash(state);
        self.source_files.hash(state);
        self.databases.hash(state);
        self.metaschema.hash(state);
        if let Some(multi) = &self.multi {
            multi.databases.hash(state);
            multi.aliases.hash(state);
        }
    }

    /// The logical names of the connected databases, from the configuration.
    /// They replace the names of the `.df` files.
    pub fn state_databases(&mut self, names: &[String]) {
        self.databases = Some(names.to_vec());
    }

    /// Whether `name` is a logical database name: one that the configuration
    /// states, else the name of a `.df` file, or `DICTDB`.
    pub fn names_database(&self, name: &str) -> bool {
        let is_name = |known: &str| known.eq_ignore_ascii_case(name);
        is_name("dictdb")
            || self.database_named(&fold_atom(name)).is_some()
            || match &self.databases {
                Some(stated) => stated.iter().any(|known| is_name(known)),
                None => self
                    .source_files
                    .iter()
                    .filter_map(|(_, path)| path.file_stem()?.to_str())
                    .any(is_name),
            }
    }

    /// Record that `file` is the `.df` at `path`. The loader calls this.
    pub fn record_source_file(&mut self, file: FileId, path: PathBuf) {
        if self.multi.is_none() {
            self.single.files.push(file);
            self.single.has_files = true;
        }
        self.source_files.push((file, path));
    }

    /// The `.df` file that declares table `id`, and the table. `None` for a
    /// table of the built-in metaschema and for a schema built in memory.
    pub fn table_source(&self, id: TableId) -> Option<(&Path, &Table)> {
        if id.is_builtin() {
            return None;
        }
        let table = self.arena.get(id.index())?;
        let path = self
            .source_files
            .iter()
            .find(|(known, _)| *known == table.source.file)
            .map(|(_, path)| path.as_path())?;
        Some((path, table))
    }

    /// The `.df` file that declares the sequence `name`, and the sequence.
    /// `None` for a name the schema does not have and for a schema built in
    /// memory.
    pub fn sequence_source(&self, name: &OxablAtom) -> Option<(&Path, &Sequence)> {
        let sequence = self.get_sequence(name)?;
        let path = self
            .source_files
            .iter()
            .find(|(known, _)| *known == sequence.source.file)
            .map(|(_, path)| path.as_path())?;
        Some((path, sequence))
    }

    /// [`sequence_source`](Self::sequence_source) by id, which tells the
    /// sequences of one name in two databases apart.
    pub fn sequence_source_by_id(&self, id: SequenceId) -> Option<(&Path, &Sequence)> {
        let sequence = self.sequence_by_id(id)?;
        let path = self
            .source_files
            .iter()
            .find(|(known, _)| *known == sequence.source.file)
            .map(|(_, path)| path.as_path())?;
        Some((path, sequence))
    }

    /// Make the built-in OpenEdge metaschema visible to this schema's lookups.
    ///
    /// The catalog is *borrowed*, not copied: the tables stay in one shared
    /// static and this schema hands out [`TableId`]s that point at it. A
    /// schema load therefore costs nothing per metaschema table, which
    /// matters because the catalog is two orders of magnitude larger than a
    /// typical application `.df`.
    ///
    /// Lookups check this schema's own tables first, so a `.df` that defines
    /// a table named `_file` — pathological but legal — shadows the
    /// dictionary's outright.
    ///
    /// [`len`](Self::len), [`is_empty`](Self::is_empty) and
    /// [`tables`](Self::tables) deliberately keep reporting *this* schema's
    /// tables only. `is_empty` is read elsewhere as "no user schema
    /// configured", and an always-present catalog must not be what makes a
    /// schema look configured.
    pub fn enable_metaschema(&mut self) {
        self.metaschema = true;
    }

    /// Whether metaschema fallback is active for this schema.
    pub fn metaschema_enabled(&self) -> bool {
        self.metaschema
    }

    pub fn revision(&self) -> SchemaRevision {
        self.revision
    }

    /// Whether the schema holds no tables and no sequences. A `.df` that only
    /// declares sequences still counts as a configured schema.
    pub fn is_empty(&self) -> bool {
        self.arena.is_empty() && self.sequences.is_empty()
    }

    /// Number of tables. Sequences are counted by
    /// [`sequence_count`](Self::sequence_count).
    pub fn len(&self) -> usize {
        self.arena.len()
    }

    pub fn sequence_count(&self) -> usize {
        self.sequences.len()
    }

    /// Case-insensitive sequence lookup by folded atom.
    #[track_caller]
    pub fn get_sequence(&self, name: &OxablAtom) -> Option<&Sequence> {
        refuse_multi(self.is_multi());
        self.sequence_index.get(name).map(|&i| &self.sequences[i])
    }

    /// `&str` convenience for [`get_sequence`](Self::get_sequence).
    #[track_caller]
    pub fn sequence(&self, name: &str) -> Option<&Sequence> {
        self.get_sequence(&fold_atom(name))
    }

    pub fn sequences(&self) -> impl Iterator<Item = &Sequence> {
        self.sequences.iter()
    }

    /// Case-insensitive lookup by folded atom. Falls through to the built-in
    /// metaschema when [`enable_metaschema`](Self::enable_metaschema) is on.
    #[track_caller]
    pub fn get(&self, name: &OxablAtom) -> Option<&Table> {
        self.get_by_id(self.table_id(name)?)
    }

    /// `&str` convenience for [`get`](Self::get): folds `name` to an atom
    /// internally so a consumer can ask `schema.table("customer")` without
    /// reaching for [`fold_atom`](crate::fold_atom). Case-insensitive, per ABL.
    #[track_caller]
    pub fn table(&self, name: &str) -> Option<&Table> {
        self.get(&fold_atom(name))
    }

    /// Lookup by dense id. Returns `None` if `id` was not produced by this
    /// `Schema`. An id into the built-in metaschema resolves against the
    /// shared catalog rather than this schema's own arena.
    pub fn get_by_id(&self, id: TableId) -> Option<&Table> {
        if id.is_builtin() {
            return crate::metaschema::metaschema().arena.get(id.index());
        }
        self.arena.get(id.index())
    }

    /// Case-insensitive id lookup restricted to this schema's own arena, never
    /// the built-in catalog.
    ///
    /// The loader uses this rather than [`table_id`](Self::table_id): an
    /// `ADD FIELD "x" OF "_file"` in a user `.df` must create or patch the
    /// *user's* `_file`, never reach into the shared catalog — which is
    /// immutable and shared by every schema in the process.
    pub(crate) fn own_table_id(&self, name: &OxablAtom) -> Option<TableId> {
        self.tables.get(name).copied()
    }

    /// Case-insensitive id lookup. This schema's own tables win; the built-in
    /// metaschema is consulted only on a miss, and only when enabled.
    ///
    /// This and the other lookups that take no database read a schema of one
    /// database: with two or more they answer `None` for every name, because
    /// a choice between the databases would give a wrong table. A test build
    /// panics there instead ([`refuse_multi`]).
    #[track_caller]
    pub fn table_id(&self, name: &OxablAtom) -> Option<TableId> {
        refuse_multi(self.is_multi());
        if self.multi.is_some() {
            None
        } else if self.metaschema {
            self.table_id_with_metaschema(name)
        } else {
            self.own_table_id(name)
        }
    }

    fn table_id_with_metaschema(&self, name: &OxablAtom) -> Option<TableId> {
        if let Some(id) = self.tables.get(name) {
            return Some(*id);
        }
        let builtin = crate::metaschema::metaschema();
        builtin
            .tables
            .get(name)
            .map(|id| TableId::builtin(id.index() as u32, DatabaseId::FIRST))
    }

    /// Resolve a (possibly abbreviated) table name, ABL-style: an exact
    /// (case-insensitive) match wins, else a leading abbreviation that matches
    /// exactly one table. An abbreviation that matches two or more tables is
    /// not legal and gives `None`.
    ///
    /// Only schema tables take abbreviations; a temp-table or buffer name must
    /// be written in full. `name` is expected to be case-folded.
    #[track_caller]
    pub fn resolve_table(&self, name: &OxablAtom) -> Option<TableId> {
        self.resolve_table_inner(name, self.metaschema)
    }

    /// Resolve an explicit record name or abbreviation with the metaschema
    /// available, even when no application schema is loaded.
    #[track_caller]
    pub fn resolve_table_with_metaschema(&self, name: &OxablAtom) -> Option<TableId> {
        self.resolve_table_inner(name, true)
    }

    #[track_caller]
    fn resolve_table_inner(&self, name: &OxablAtom, metaschema: bool) -> Option<TableId> {
        refuse_multi(self.is_multi());
        if self.multi.is_some() {
            return None;
        }
        let exact = if metaschema {
            self.table_id_with_metaschema(name)
        } else {
            self.own_table_id(name)
        };
        if let Some(id) = exact {
            return Some(id);
        }
        let mut hits = self.prefix_matches(name.as_ref());
        if metaschema {
            hits = hits.merge(
                crate::metaschema::metaschema()
                    .prefix_matches(name.as_ref())
                    .map(|id| TableId::builtin(id.index() as u32, DatabaseId::FIRST)),
            );
        }
        match hits {
            PrefixMatch::One(id) => Some(id),
            PrefixMatch::None | PrefixMatch::Many => None,
        }
    }

    /// The name of the own table `id`, as a search of a name index reads it.
    #[inline]
    fn indexed_name(&self, id: TableId) -> &str {
        oxabl_common::test_tally::count(oxabl_common::test_tally::SCHEMA_NAME_READ);
        self.arena[id.index()].name.as_str()
    }

    /// The tables of this schema's own arena whose name starts with `prefix`.
    fn prefix_matches(&self, prefix: &str) -> PrefixMatch {
        let start = self.name_slot(prefix).unwrap_or_else(|at| at);
        let mut it = self.by_name[start..]
            .iter()
            .take_while(|&&id| self.indexed_name(id).starts_with(prefix));
        match (it.next(), it.next()) {
            (Some(&id), None) => PrefixMatch::One(id),
            (Some(_), Some(_)) => PrefixMatch::Many,
            _ => PrefixMatch::None,
        }
    }

    pub fn tables(&self) -> impl Iterator<Item = (TableId, &Table)> {
        self.arena
            .iter()
            .enumerate()
            .map(|(i, t)| (TableId::new(i as u32), t))
    }

    pub(crate) fn bump_revision(&mut self) {
        self.revision = self.revision.bump();
    }

    pub(crate) fn insert_table(&mut self, table: Table) -> TableId {
        let id = TableId::new(self.arena.len() as u32);
        let at = self.name_slot(table.name.as_str()).unwrap_or_else(|at| at);
        self.by_name.insert(at, id);
        self.tables.insert(table.name.clone(), id);
        self.arena.push(table);
        id
    }

    /// Add `sequence`, replacing an earlier one of the same name. Returns the
    /// replaced sequence's source span, if any.
    pub(crate) fn insert_sequence(&mut self, sequence: Sequence) -> Option<FileSpan> {
        if let Some(&i) = self.sequence_index.get(&sequence.name) {
            let previous = self.sequences[i].source;
            self.sequences[i] = sequence;
            return Some(previous);
        }
        self.sequence_index
            .insert(sequence.name.clone(), self.sequences.len());
        self.sequences.push(sequence);
        None
    }

    pub(crate) fn replace_table(&mut self, id: TableId, table: Table) {
        // Not a `debug_assert`: masking the flag off in release would write
        // to an unrelated user table at the masked index, silently.
        assert!(!id.is_builtin(), "the built-in catalog is immutable");
        let slot = self.arena.get_mut(id.index()).expect("valid TableId");
        *slot = table;
    }

    pub(crate) fn table_mut(&mut self, id: TableId) -> &mut Table {
        assert!(!id.is_builtin(), "the built-in catalog is immutable");
        &mut self.arena[id.index()]
    }

    /// The position of `name` among `by_name`, or the one where it would go.
    fn name_slot(&self, name: &str) -> Result<usize, usize> {
        self.by_name
            .binary_search_by(|&id| self.indexed_name(id).cmp(name))
    }

    /// The position of `id` among `by_name`. The table must still carry the
    /// name that `by_name` was sorted by, and no other table has it.
    fn by_name_position(&self, id: TableId) -> Option<usize> {
        let name = self.arena.get(id.index())?.name.as_str();
        let at = self.name_slot(name).ok()?;
        (self.by_name[at] == id).then_some(at)
    }

    /// Give table `id` the name `to`. The caller has checked that no other
    /// table has that name.
    pub(crate) fn rename_table(&mut self, id: TableId, to: &str) {
        assert!(!id.is_builtin(), "the built-in catalog is immutable");
        let Some(at) = self.by_name_position(id) else {
            return;
        };
        self.by_name.remove(at);
        let table = &mut self.arena[id.index()];
        self.tables.remove(&table.name);
        table.name = fold_atom(to);
        table.display_name = to.to_string();
        self.tables.insert(table.name.clone(), id);
        let at = self
            .name_slot(self.arena[id.index()].name.as_str())
            .unwrap_or_else(|at| at);
        self.by_name.insert(at, id);
    }

    /// Remove table `id`. Its arena slot stays, with no name that leads to it,
    /// until [`compact`](Self::compact), so a drop costs no rebuild of the
    /// dense ids.
    pub(crate) fn remove_table(&mut self, id: TableId) {
        assert!(!id.is_builtin(), "the built-in catalog is immutable");
        let Some(at) = self.by_name_position(id) else {
            return;
        };
        self.by_name.remove(at);
        self.tables.remove(&self.arena[id.index()].name);
        self.tombstones.push(id);
    }

    /// Give back the spare capacity of the vectors of each table. A schema lives
    /// for the whole run. The merge takes the exact size for most of them, and
    /// this costs nothing for those.
    pub(crate) fn shrink(&mut self) {
        for table in &mut self.arena {
            table.fields.shrink_to_fit();
            table.indexes.shrink_to_fit();
            for index in &mut table.indexes {
                index.fields.shrink_to_fit();
            }
            for field in &mut table.fields {
                field.extras.shrink_to_fit();
            }
        }
    }

    /// Close the arena slots of removed tables and the positions of removed
    /// sequences, so that `TableId`s are dense again. Every `TableId` and
    /// sequence position taken before it is stale.
    pub(crate) fn compact(&mut self) {
        if !self.tombstones.is_empty() {
            let mut dead = vec![false; self.arena.len()];
            for id in self.tombstones.drain(..) {
                dead[id.index()] = true;
            }
            let mut moved = vec![u32::MAX; self.arena.len()];
            let mut next = 0u32;
            for (slot, gone) in dead.iter().enumerate() {
                if !gone {
                    moved[slot] = next;
                    next += 1;
                }
            }
            let mut slot = 0;
            self.arena.retain(|_| {
                slot += 1;
                !dead[slot - 1]
            });
            for id in self.tables.values_mut() {
                *id = TableId::new(moved[id.index()]);
            }
            for id in &mut self.by_name {
                *id = TableId::new(moved[id.index()]);
            }
        }
        if !self.dead_sequences.is_empty() {
            let mut dead = vec![false; self.sequences.len()];
            for at in self.dead_sequences.drain(..) {
                dead[at] = true;
            }
            let mut at = 0;
            self.sequences.retain(|_| {
                at += 1;
                !dead[at - 1]
            });
            self.sequence_index.clear();
            for (at, sequence) in self.sequences.iter().enumerate() {
                self.sequence_index.insert(sequence.name.clone(), at);
            }
        }
    }

    /// Give sequence `from` the name `to`. The caller has checked that no
    /// other sequence has that name.
    pub(crate) fn rename_sequence(&mut self, from: &OxablAtom, to: &str) {
        let Some(at) = self.sequence_index.remove(from) else {
            return;
        };
        let sequence = &mut self.sequences[at];
        sequence.name = fold_atom(to);
        sequence.display_name = to.to_string();
        self.sequence_index.insert(sequence.name.clone(), at);
    }

    /// Remove sequence `name`; its place stays until [`compact`](Self::compact).
    pub(crate) fn remove_sequence(&mut self, name: &OxablAtom) {
        if let Some(at) = self.sequence_index.remove(name) {
            self.dead_sequences.push(at);
        }
    }

    pub(crate) fn sequence_mut(&mut self, name: &OxablAtom) -> Option<&mut Sequence> {
        let at = *self.sequence_index.get(name)?;
        self.sequences.get_mut(at)
    }
}

/// How many tables a name prefix matches, keeping the table when it is one.
#[derive(Debug, Clone, Copy)]
enum PrefixMatch {
    None,
    One(TableId),
    Many,
}

impl PrefixMatch {
    fn map(self, f: impl FnOnce(TableId) -> TableId) -> Self {
        match self {
            PrefixMatch::One(id) => PrefixMatch::One(f(id)),
            other => other,
        }
    }

    fn merge(self, other: Self) -> Self {
        match (self, other) {
            (PrefixMatch::None, m) | (m, PrefixMatch::None) => m,
            _ => PrefixMatch::Many,
        }
    }
}

impl Default for Schema {
    fn default() -> Self {
        Schema::empty()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_ast::Span;
    use oxabl_common::FileId;

    fn span() -> FileSpan {
        FileSpan {
            file: FileId::UNKNOWN,
            span: Span { start: 0, end: 0 },
        }
    }

    fn new_table(name: &str) -> Table {
        Table::new(name, span())
    }

    #[test]
    fn empty_schema_reports_empty() {
        let s = Schema::empty();
        assert!(s.is_empty());
        assert_eq!(s.len(), 0);
        assert_eq!(s.revision().raw(), 0);
    }

    #[test]
    fn insert_and_lookup_case_insensitive() {
        let mut s = Schema::empty();
        let id = s.insert_table(new_table("Customer"));
        assert_eq!(s.len(), 1);
        assert_eq!(s.table_id(&fold_atom("CUSTOMER")), Some(id));
        assert_eq!(
            s.get(&fold_atom("customer")).unwrap().display_name,
            "Customer"
        );
        assert_eq!(s.get_by_id(id).unwrap().display_name, "Customer");
    }

    #[test]
    fn revision_bumps_monotonically() {
        let mut s = Schema::empty();
        assert_eq!(s.revision().raw(), 0);
        s.bump_revision();
        assert_eq!(s.revision().raw(), 1);
        s.bump_revision();
        assert_eq!(s.revision().raw(), 2);
    }

    #[test]
    fn schema_type_classifies_primitives() {
        assert_eq!(SchemaType::classify("integer"), SchemaType::Integer);
        assert_eq!(SchemaType::classify("INTEGER"), SchemaType::Integer);
        assert_eq!(SchemaType::classify("Int64"), SchemaType::Int64);
        assert_eq!(SchemaType::classify("datetime-tz"), SchemaType::DatetimeTz);
        assert_eq!(SchemaType::classify("CHARACTER"), SchemaType::Character);
        assert_eq!(SchemaType::classify("blob"), SchemaType::Blob);
    }

    #[test]
    fn schema_type_classifies_unknown() {
        match SchemaType::classify("com-handle") {
            SchemaType::Unknown(atom) => assert_eq!(atom, fold_atom("com-handle")),
            other => panic!("expected Unknown, got {other:?}"),
        }
    }

    #[test]
    fn table_field_lookup_case_insensitive() {
        let mut t = new_table("Order");
        t.fields
            .push(Field::new("CustNum", SchemaType::Integer, span()));
        assert!(t.get_field(&fold_atom("custnum")).is_some());
        assert!(t.get_field(&fold_atom("other")).is_none());
    }

    fn push_field(t: &mut Table, name: &str) {
        t.fields
            .push(Field::new(name, SchemaType::Character, span()));
    }

    #[test]
    fn resolve_field_exact_match_wins() {
        let mut t = new_table("widget-cfg");
        push_field(&mut t, "Class");
        push_field(&mut t, "Methods");
        push_field(&mut t, "Source");
        // Full name, any casing.
        match t.resolve_field(&fold_atom("methods")) {
            FieldResolution::Unique(f) => assert_eq!(f.name, fold_atom("methods")),
            other => panic!("expected Unique, got {other:?}"),
        }
    }

    #[test]
    fn resolve_field_unique_prefix_resolves() {
        let mut t = new_table("widget-cfg");
        push_field(&mut t, "Class");
        push_field(&mut t, "Methods");
        push_field(&mut t, "Source");
        // `method` is an unambiguous abbreviation of `Methods`.
        match t.resolve_field(&fold_atom("method")) {
            FieldResolution::Unique(f) => assert_eq!(f.name, fold_atom("methods")),
            other => panic!("expected Unique, got {other:?}"),
        }
    }

    #[test]
    fn resolve_field_ambiguous_prefix_is_ambiguous() {
        let mut t = new_table("Order");
        push_field(&mut t, "customer-number");
        push_field(&mut t, "customer-name");
        push_field(&mut t, "order-number");
        // `customer` prefixes two fields → not a legal abbreviation.
        assert_eq!(
            t.resolve_field(&fold_atom("customer")),
            FieldResolution::Ambiguous
        );
    }

    #[test]
    fn resolve_field_exact_beats_longer_prefix_sibling() {
        let mut t = new_table("Order");
        push_field(&mut t, "order");
        push_field(&mut t, "order-number");
        // `order` matches a field exactly even though it's also a prefix of
        // `order-number`; the exact match must win, not report Ambiguous.
        match t.resolve_field(&fold_atom("order")) {
            FieldResolution::Unique(f) => assert_eq!(f.name, fold_atom("order")),
            other => panic!("expected Unique exact, got {other:?}"),
        }
    }

    #[test]
    fn resolve_field_no_match_is_not_found() {
        let mut t = new_table("widget-cfg");
        push_field(&mut t, "Class");
        push_field(&mut t, "Methods");
        assert_eq!(
            t.resolve_field(&fold_atom("nonexistent")),
            FieldResolution::NotFound
        );
    }

    #[test]
    fn resolve_table_takes_an_exact_name_or_a_unique_abbreviation() {
        let mut s = Schema::empty();
        let gadgets = s.insert_table(new_table("Gadgets"));
        let order = s.insert_table(new_table("order"));
        let orders = s.insert_table(new_table("orders"));
        s.insert_table(new_table("gad-line"));

        assert_eq!(s.resolve_table(&fold_atom("GADGETS")), Some(gadgets));
        assert_eq!(s.resolve_table(&fold_atom("gadget")), Some(gadgets));
        assert_eq!(s.resolve_table(&fold_atom("gadg")), Some(gadgets));
        // An exact name beats the longer table it is a prefix of.
        assert_eq!(s.resolve_table(&fold_atom("order")), Some(order));
        assert_eq!(s.resolve_table(&fold_atom("orders")), Some(orders));
        // A prefix of two tables is not an abbreviation.
        assert_eq!(s.resolve_table(&fold_atom("gad")), None);
        assert_eq!(s.resolve_table(&fold_atom("ord")), None);
        assert_eq!(s.resolve_table(&fold_atom("gadgetsx")), None);
        // The exact lookup stays exact.
        assert_eq!(s.table_id(&fold_atom("gadget")), None);
    }

    #[test]
    fn may_name_table_takes_a_table_or_the_leading_part_of_one() {
        let mut s = Schema::empty();
        s.insert_table(new_table("order"));
        s.insert_table(new_table("orders"));
        s.insert_table(new_table("Gadgets"));
        for name in ["order", "orders", "ord", "o", "gadget", "GADGETS"] {
            assert!(s.may_name_table(&fold_atom(name)), "{name}");
        }
        // A name that is no table and the start of none, and a longer one.
        for name in ["widget", "gadgetsx", "rder"] {
            assert!(!s.may_name_table(&fold_atom(name)), "{name}");
        }
        // The built-in catalog counts only when it is enabled.
        assert!(!s.may_name_table(&fold_atom("_areast")));
        s.enable_metaschema();
        assert!(s.may_name_table(&fold_atom("_areast")));
    }

    #[test]
    fn resolve_table_counts_catalog_tables_as_candidates() {
        let mut s = Schema::empty();
        s.insert_table(new_table("customer"));
        assert_eq!(s.resolve_table(&fold_atom("_areast")), None);
        s.enable_metaschema();
        let status = s
            .table_id(&fold_atom("_areastatus"))
            .expect("catalog table");
        assert_eq!(s.resolve_table(&fold_atom("_areast")), Some(status));
        assert_eq!(
            s.resolve_table(&fold_atom("_fil")),
            None,
            "_file, _filelist"
        );
        assert!(s.resolve_table(&fold_atom("cust")).is_some());
    }
}
