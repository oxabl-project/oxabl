//! The wire contract for the oxabl daemon's `oxabl/*` methods.
//!
//! One crate defines the wire, and it depends on serde and `dunce` (the canonical form
//! of a path on Windows) and nothing else. The desktop client needs to name a request
//! type; it must not pull salsa, the pipeline, and the whole analysis stack in to do so.
//! Any `oxabl_*` dependency added here defeats the point of the crate existing.
//!
//! # Transport
//!
//! JSON-RPC over the framing the language server already speaks, with `oxabl/*`
//! methods beside the LSP surface rather than in a second protocol. The transport
//! carries an arbitrary method string, so a custom method costs nothing.
//!
//! # The contract version
//!
//! [`CONTRACT_VERSION`] is compared **by value** at the handshake. A client and
//! daemon at different versions refuse to proceed rather than misinterpret each
//! other, and the refusal names both numbers so the mismatch is diagnosable from
//! one message. Bump it whenever a type here changes shape.
//!
//! The current contract is 14. It is not compatible with 13: there is no
//! negotiation step and no window in which the two interoperate, so a client and
//! a daemon have to be built from the same contract and deployed together. A
//! client that finds a daemon speaking another contract is refused at the
//! handshake rather than allowed to proceed on a guess.
//!
//! One contract spans many builds, and a daemon answers with its own code, so a
//! registration also names the build ([`Registration::daemon_version`] and
//! [`Registration::build`]): a daemon that outlived an upgrade reads `oxabl.toml`
//! with the older rules.
//!
//! # Unsourceable values
//!
//! Some slots have no source yet — a compile-time estimate needs a build daemon
//! that does not exist. Those are [`Sourced`], never a bare `Option`: an `Option`
//! invites `unwrap_or_default`, and a plausible fabricated zero is a worse failure
//! than an honest gap. Under-reporting impact is the failure mode this product
//! cannot survive.
//!
//! A whole answer can be unsourceable for the same reason, so `oxabl/impact` and
//! `oxabl/freshness` return [`Sourced<ImpactResponse>`](Sourced) and
//! [`Sourced<FreshnessResponse>`](Sourced) rather than the bare response. A
//! workspace with no include configuration can populate no dependency graph, and
//! the empty answer it would otherwise give is indistinguishable from the true
//! answer for a file nothing references (R22, KTD13). The same type carries the
//! refusal that carries a missing field, so a client has one thing to render, and
//! the reason names the remedy.

use std::path::{Path, PathBuf};

use serde::{Deserialize, Deserializer, Serialize, Serializer};

/// The wire contract's version, compared by value at the handshake.
///
/// Bump on any shape change to a type in this crate. There is no negotiation and
/// no compatibility window: both products are pre-1.0 and are built together, so a
/// mismatch means one side is stale and should be told so rather than accommodated.
pub const CONTRACT_VERSION: u32 = 14;

/// The `oxabl/*` method names, as they travel.
pub mod method {
    pub const HANDSHAKE: &str = "oxabl/handshake";
    pub const IMPACT: &str = "oxabl/impact";
    pub const SYMBOL_SEARCH: &str = "oxabl/symbolSearch";
    pub const FRESHNESS: &str = "oxabl/freshness";
    pub const REINDEX: &str = "oxabl/reindex";
    pub const TOOLS: &str = "oxabl/tools";
    pub const TOOL: &str = "oxabl/tool";
    pub const SCHEMA_TREE: &str = "oxabl/schemaTree";
    pub const TABLE_USAGE: &str = "oxabl/tableUsage";
    pub const FIELD_USAGE: &str = "oxabl/fieldUsage";
    pub const INDEX_USAGE: &str = "oxabl/indexUsage";
    pub const RELATIONS: &str = "oxabl/relations";
    pub const WHAT_IF: &str = "oxabl/whatIf";
    pub const TRANSACTION_BLOCKS: &str = "oxabl/transactionBlocks";
}

/// A method this crate knows, or one it does not.
///
/// [`Method::Unknown`] is explicit rather than an error, so a daemon meeting a
/// method from a newer client can answer "I do not know that one" for *that
/// request* instead of failing the message and leaving the client waiting.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Method {
    Handshake,
    Impact,
    SymbolSearch,
    Freshness,
    Reindex,
    Tools,
    Tool,
    SchemaTree,
    TableUsage,
    FieldUsage,
    IndexUsage,
    Relations,
    WhatIf,
    TransactionBlocks,
    Unknown(String),
}

impl Method {
    /// Classify a method name off the wire.
    pub fn from_name(name: &str) -> Self {
        match name {
            method::HANDSHAKE => Method::Handshake,
            method::IMPACT => Method::Impact,
            method::SYMBOL_SEARCH => Method::SymbolSearch,
            method::FRESHNESS => Method::Freshness,
            method::REINDEX => Method::Reindex,
            method::TOOLS => Method::Tools,
            method::TOOL => Method::Tool,
            method::SCHEMA_TREE => Method::SchemaTree,
            method::TABLE_USAGE => Method::TableUsage,
            method::FIELD_USAGE => Method::FieldUsage,
            method::INDEX_USAGE => Method::IndexUsage,
            method::RELATIONS => Method::Relations,
            method::WHAT_IF => Method::WhatIf,
            method::TRANSACTION_BLOCKS => Method::TransactionBlocks,
            other => Method::Unknown(other.to_string()),
        }
    }

    /// The name this method travels under.
    pub fn name(&self) -> &str {
        match self {
            Method::Handshake => method::HANDSHAKE,
            Method::Impact => method::IMPACT,
            Method::SymbolSearch => method::SYMBOL_SEARCH,
            Method::Freshness => method::FRESHNESS,
            Method::Reindex => method::REINDEX,
            Method::Tools => method::TOOLS,
            Method::Tool => method::TOOL,
            Method::SchemaTree => method::SCHEMA_TREE,
            Method::TableUsage => method::TABLE_USAGE,
            Method::FieldUsage => method::FIELD_USAGE,
            Method::IndexUsage => method::INDEX_USAGE,
            Method::Relations => method::RELATIONS,
            Method::WhatIf => method::WHAT_IF,
            Method::TransactionBlocks => method::TRANSACTION_BLOCKS,
            Method::Unknown(name) => name,
        }
    }

    /// Whether this is a method the daemon can serve.
    pub fn is_known(&self) -> bool {
        !matches!(self, Method::Unknown(_))
    }
}

// ---------------------------------------------------------------------------
// Honest values
// ---------------------------------------------------------------------------

/// A value the daemon may not be able to source.
///
/// Deliberately not `Option<T>`. An `Option` reads as "maybe absent" and the
/// nearest habit is `unwrap_or_default`, which for every slot this wraps means
/// rendering a zero that claims something false. This type carries the *reason*
/// instead and offers no default, so a client either shows the value or shows that
/// there is none.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub enum Sourced<T> {
    Available { value: T },
    Unavailable { reason: String },
}

impl<T> Sourced<T> {
    /// The value, when there is one. There is deliberately no `unwrap_or`.
    pub fn value(&self) -> Option<&T> {
        match self {
            Sourced::Available { value } => Some(value),
            Sourced::Unavailable { .. } => None,
        }
    }

    /// Why the value is unavailable, when it is.
    pub fn reason(&self) -> Option<&str> {
        match self {
            Sourced::Available { .. } => None,
            Sourced::Unavailable { reason } => Some(reason),
        }
    }

    /// An unavailable value with its reason.
    pub fn unavailable(reason: impl Into<String>) -> Self {
        Sourced::Unavailable {
            reason: reason.into(),
        }
    }
}

// ---------------------------------------------------------------------------
// Shared shapes
// ---------------------------------------------------------------------------

/// A byte range in a file's own bytes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct ByteSpan {
    pub start: u32,
    pub end: u32,
}

/// What an impact query is asked about.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum Subject {
    /// A workspace file, by absolute path.
    File { path: String },
    /// A schema table, by folded name. It carries no CRC: a CRC needs a compiler,
    /// and a table id means nothing outside the schema that minted it.
    Table {
        name: String,
        /// The logical name of its database, with two or more databases.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        database: Option<String>,
    },
    /// A schema sequence, by folded name. The answer also lists the files that
    /// call `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE`, which can read any
    /// sequence.
    Sequence {
        name: String,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        database: Option<String>,
    },
}

/// Why one file depends on another — the cause an impact answer groups by.
///
/// Mirrors the engine's edge kinds. Defined here rather than re-exported so this
/// crate stays free of engine dependencies; the daemon maps between the two, and
/// the tags are identical so a mismatch is visible in one diff.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Cause {
    DirectInclude,
    TransitiveInclude,
    SchemaTable,
    Class,
    Program,
    SharedProducer,
    SchemaSequence,
}

impl Cause {
    /// Every cause, in the order an answer renders its groups.
    pub const ALL: [Cause; 7] = [
        Cause::DirectInclude,
        Cause::TransitiveInclude,
        Cause::SchemaTable,
        Cause::Class,
        Cause::Program,
        Cause::SharedProducer,
        Cause::SchemaSequence,
    ];

    /// A short label for a group header.
    pub fn label(self) -> &'static str {
        match self {
            Cause::DirectInclude => "Direct include",
            Cause::TransitiveInclude => "Transitive include",
            Cause::SchemaTable => "Schema table",
            Cause::Class => "Class reference",
            Cause::Program => "Program reference",
            Cause::SharedProducer => "Shared producer",
            Cause::SchemaSequence => "Schema sequence",
        }
    }
}

/// Which state an answer measured (R19).
///
/// Always stated, because the same symbol yields different numbers depending on
/// whether an editor is attached, and an answer that did not say which it measured
/// would be unreproducible.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum Provenance {
    /// Files as they are on disk. No editor client is contributing buffers.
    Disk,
    /// Files on disk, overlaid with the unsaved buffers connected editors hold.
    WorkingTree {
        /// How many editor clients are contributing, and how many buffers they
        /// hold unsaved — so "working tree" is a quantity rather than a mood.
        editor_clients: u32,
        unsaved_buffers: u32,
    },
}

/// The schema an answer was computed against (R17).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SchemaIdentity {
    /// The revision the model resolved under. `0` means no schema was loaded,
    /// which is a different fact from a schema with no tables.
    pub revision: u32,
    pub table_count: u32,
    /// Whether a schema was loaded at all.
    pub loaded: bool,
}

// ---------------------------------------------------------------------------
// oxabl/schemaTree
// ---------------------------------------------------------------------------

/// What a schema tree request asks for.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTreeRequest {
    /// One table of one configured `.df` file, instead of the whole tree.
    #[serde(default)]
    pub table: Option<SchemaTableQuery>,
    /// Add the `attributes` of each node: the keyword and value spans of the
    /// directive that declares it, from the lossless tree.
    #[serde(default)]
    pub attributes: bool,
}

/// One table of one configured `.df` file.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTableQuery {
    /// The `path` of a database in the tree answer.
    pub database: PathBuf,
    /// Its `logicalName` there, which chooses the database of a shared file.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub logical_name: Option<String>,
    /// A table name, case-insensitive.
    pub table: String,
}

/// The schema tree, or one table of it, and the schema the session resolved.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTreeResponse {
    pub schema: SchemaIdentity,
    pub answer: SchemaTreeAnswer,
}

/// The two shapes a request can ask for.
///
/// The tag is `kind`, and the fields of the answer sit beside it, as they do in
/// the pipeline's own serialization of a tree. `Table(None)` is a request for a
/// table the database does not have: it answers `{"kind":"table","table":null}`.
// The tree and the table answer are the shapes of the wire contract, so the
// table is not boxed: a client names `SchemaTableAnswer` with its table inline.
#[allow(clippy::large_enum_variant)]
#[derive(Debug, Clone, PartialEq)]
pub enum SchemaTreeAnswer {
    Tree(SchemaTreeView),
    Table(Option<SchemaTableAnswer>),
}

impl Serialize for SchemaTreeAnswer {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        #[derive(Serialize)]
        #[serde(rename_all = "camelCase")]
        struct Tree<'a> {
            kind: &'static str,
            #[serde(flatten)]
            view: &'a SchemaTreeView,
        }
        #[derive(Serialize)]
        #[serde(rename_all = "camelCase")]
        struct Table<'a> {
            kind: &'static str,
            #[serde(flatten)]
            answer: &'a SchemaTableAnswer,
        }
        #[derive(Serialize)]
        #[serde(rename_all = "camelCase")]
        struct NoTable {
            kind: &'static str,
            table: Option<SchemaTreeTable>,
        }
        match self {
            SchemaTreeAnswer::Tree(view) => Tree { kind: "tree", view }.serialize(serializer),
            SchemaTreeAnswer::Table(Some(answer)) => Table {
                kind: "table",
                answer,
            }
            .serialize(serializer),
            SchemaTreeAnswer::Table(None) => NoTable {
                kind: "table",
                table: None,
            }
            .serialize(serializer),
        }
    }
}

impl<'de> Deserialize<'de> for SchemaTreeAnswer {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        #[derive(Deserialize)]
        #[serde(tag = "kind", rename_all = "camelCase")]
        enum Wire {
            Tree(SchemaTreeView),
            Table(Box<TableFields>),
        }
        #[derive(Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct TableFields {
            #[serde(default)]
            database: Option<SchemaTableDatabase>,
            #[serde(default)]
            table: Option<SchemaTreeTable>,
        }
        Ok(match Wire::deserialize(deserializer)? {
            Wire::Tree(view) => SchemaTreeAnswer::Tree(view),
            Wire::Table(fields) => {
                let TableFields { database, table } = *fields;
                SchemaTreeAnswer::Table(match (database, table) {
                    (Some(database), Some(table)) => Some(SchemaTableAnswer { database, table }),
                    _ => None,
                })
            }
        })
    }
}

/// The configured schema, or why there is none. The field names and the skip
/// rules are those of `oxabl_pipeline::schema_view::SchemaView`.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTreeView {
    #[serde(default, serialize_with = "path_opt_text")]
    pub config: Option<PathBuf>,
    pub databases: Vec<SchemaTreeDatabase>,
    #[serde(default, serialize_with = "paths_text")]
    pub directories: Vec<PathBuf>,
    pub reason: Option<String>,
    pub warnings: Vec<String>,
}

/// One `.df` file. `text` is not on the wire: a client reads the file.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTreeDatabase {
    pub name: String,
    /// The logical name of the database, with two or more databases.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub logical_name: Option<String>,
    #[serde(serialize_with = "path_text")]
    pub path: PathBuf,
    pub complete: bool,
    pub problems: Vec<SchemaTreeProblem>,
    pub tables: Vec<SchemaTreeTable>,
    pub sequences: Vec<SchemaTreeSequence>,
}

/// A problem the loader or the parser found in a `.df` file.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTreeProblem {
    pub severity: String,
    pub code: String,
    pub message: String,
    /// Where the pipeline's `range` is, in bytes.
    pub span: Option<ByteSpan>,
}

/// A table as one `.df` file leaves it.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTreeTable {
    pub name: String,
    pub declared: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub label: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub dump_name: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub area: Option<String>,
    pub hidden: bool,
    pub frozen: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub category: Option<String>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub multitenant: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub keep_default_area: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub buffer_pool: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub encryption: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub cipher_name: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub triggers: Vec<SchemaTreeTrigger>,
    pub fields: Vec<SchemaTreeField>,
    pub indexes: Vec<SchemaTreeIndex>,
    /// The place of the name in the file.
    pub span: ByteSpan,
    /// The directive's attributes, when the request asked for them.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attributes: Vec<SchemaAttributeRef>,
}

/// A field as one `.df` file leaves it.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTreeField {
    pub name: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub data_type: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub extent: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub format: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub label: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub initial: Option<String>,
    pub mandatory: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub decimals: Option<u32>,
    pub case_sensitive: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub help: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub order: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub column_label: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub lob_area: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub lob_bytes: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub lob_size: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub clob_codepage: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub clob_collation: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub clob_type: Option<u32>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub triggers: Vec<SchemaTreeTrigger>,
    pub span: ByteSpan,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attributes: Vec<SchemaAttributeRef>,
}

/// A trigger of a table or a field.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTreeTrigger {
    pub event: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub procedure: Option<String>,
    #[serde(rename = "override")]
    pub overridable: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub crc: Option<String>,
}

/// An index as one `.df` file leaves it.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTreeIndex {
    pub name: String,
    pub unique: bool,
    pub primary: bool,
    pub word: bool,
    pub inactive: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_local: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    pub fields: Vec<SchemaTreeIndexField>,
    pub span: ByteSpan,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attributes: Vec<SchemaAttributeRef>,
}

/// One component of an index.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTreeIndexField {
    pub name: String,
    pub ascending: bool,
    pub abbreviated: bool,
}

/// A sequence as one `.df` file leaves it.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTreeSequence {
    pub name: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub initial: Option<i64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub increment: Option<i64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub min_value: Option<i64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub max_value: Option<i64>,
    pub cycle_on_limit: bool,
    pub span: ByteSpan,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attributes: Vec<SchemaAttributeRef>,
}

/// One attribute of a directive: the keyword token and the token of its value,
/// when it has one. The text of `keyword` is the attribute name.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaAttributeRef {
    pub name: String,
    pub keyword: ByteSpan,
    pub value: Option<ByteSpan>,
}

/// The answer to a request for one table.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTableAnswer {
    pub database: SchemaTableDatabase,
    pub table: SchemaTreeTable,
}

/// The database a table answer came from.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaTableDatabase {
    pub name: String,
    /// The logical name of the database, with two or more databases.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub logical_name: Option<String>,
    #[serde(serialize_with = "path_text")]
    pub path: PathBuf,
    pub complete: bool,
}

fn is_zero(count: &u32) -> bool {
    *count == 0
}

/// A path as text, with replacement characters where it is not UTF-8, as the
/// pipeline's schema view writes it.
fn path_text<S>(path: &Path, serializer: S) -> Result<S::Ok, S::Error>
where
    S: Serializer,
{
    serializer.serialize_str(&path.to_string_lossy())
}

fn path_opt_text<S>(path: &Option<PathBuf>, serializer: S) -> Result<S::Ok, S::Error>
where
    S: Serializer,
{
    match path {
        Some(path) => serializer.serialize_some(&path.to_string_lossy()),
        None => serializer.serialize_none(),
    }
}

fn paths_text<S>(paths: &[PathBuf], serializer: S) -> Result<S::Ok, S::Error>
where
    S: Serializer,
{
    use serde::ser::SerializeSeq;
    let mut seq = serializer.serialize_seq(Some(paths.len()))?;
    for path in paths {
        seq.serialize_element(&path.to_string_lossy())?;
    }
    seq.end()
}

/// Why a completed workspace pass never landed as current (R6).
///
/// A variant rather than a message because the client has to be able to tell the
/// causes apart without reading prose, and they do not share a remedy: a moving
/// buffer settles when the user stops typing, while changed rules stay changed
/// until the workspace is indexed under them. Every cause here describes state
/// the daemon itself changed while the pass ran, which is why none of them can be
/// inferred from a file on disk.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum StalenessCause {
    /// Unsaved buffers changed while the pass ran, so the answer describes source
    /// the editor has already moved past.
    BuffersMoved,
    /// The schema revision was bumped while the pass ran, so the answer resolves
    /// table references against a schema the session has already replaced (R3).
    SchemaChanged,
    /// A configuration was installed while the pass ran, so the answer was built
    /// under include paths or severities the session no longer holds (R3).
    ConfigurationChanged,
}

/// How current the index is (R20).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub enum IndexState {
    /// The workspace pass is running. No answer is available yet.
    Indexing { indexed: u32, total: u32 },
    /// The index reflects what the daemon last read.
    Ready,
    /// Files changed after the last pass. An answer computed now is stale and must
    /// be presented as such.
    Stale { changed_files: u32 },
    /// The daemon ran its whole attempt budget and every pass was superseded before
    /// it landed, so the answer comes from the last pass that completed (R4, R6).
    ///
    /// Separate from `Stale` because the two have different remedies and different
    /// evidence. `Stale` counts files that moved on disk and is answered by
    /// `oxabl/reindex`; this one counts attempts, carries no file count because the
    /// disk never moved, and is answered by asking again once the buffers settle.
    /// It must never be collapsed into `Ready`: the answer is populated, so an
    /// unflagged one would read as all-clear.
    Superseded {
        cause: StalenessCause,
        /// Passes the daemon ran before it answered with the one it had.
        attempts: u32,
    },
}

/// Index freshness, and the pass's own numbers.
// No `Eq`: `unresolved_ratio` is a float. The ratio is reported, not matched on.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Freshness {
    pub state: IndexState,
    /// Files the last completed pass covered.
    pub indexed_files: u32,
    /// Files the pass could not analyse. Never folded into `indexed_files`: a file
    /// nobody could read is not a file that depends on nothing.
    pub unanalysed_files: u32,
    /// Unresolved references as a share of every reference the pass attempted,
    /// so an answer's trustworthiness is legible rather than assumed.
    pub unresolved_ratio: f64,
    /// Edges the pass resolved but could not name a file for, because the id came
    /// from an index it does not own.
    ///
    /// Reported separately from `unresolved_ratio` because the two are different
    /// gaps: an unresolved reference is a name the workspace failed to supply,
    /// while these resolved and only lost their path. One number could not say
    /// which had happened, and folding them would claim a workspace gap that does
    /// not exist.
    pub unnameable_edges: u32,
    /// How long the last completed pass took.
    pub last_pass_millis: Sourced<u64>,
}

// ---------------------------------------------------------------------------
// oxabl/handshake
// ---------------------------------------------------------------------------

/// Which client is connecting. Recorded for reporting only — the daemon gates no
/// capability by client (KTD5), and this field must never become a permission.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ClientKind {
    /// An editor's language client, which also contributes unsaved buffers.
    Editor,
    /// The desktop app.
    Desktop,
    /// A batch run.
    Cli,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct HandshakeRequest {
    pub contract_version: u32,
    pub client: ClientKind,
    /// The workspace root the client wants a session for.
    pub workspace_root: String,
}

impl HandshakeRequest {
    /// A handshake at this build's contract version.
    pub fn new(client: ClientKind, workspace_root: impl Into<String>) -> Self {
        HandshakeRequest {
            contract_version: CONTRACT_VERSION,
            client,
            workspace_root: workspace_root.into(),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct HandshakeResponse {
    pub contract_version: u32,
    /// The root the daemon resolved, which need not be the spelling the client
    /// sent.
    ///
    /// The daemon keys one session per resolved root, so a client that reached the
    /// tree through a symlink or a relative path is answered with the resolved
    /// form. A client that compares this against what it sent will see them differ
    /// and must not read that as a different workspace: it is the same tree, named
    /// the way every later answer from this daemon names it.
    pub workspace_root: String,
    /// The version of the binary that runs the daemon, for a human reading a
    /// mismatch report.
    pub daemon_version: String,
    /// How many clients this session now serves, so "two clients, one index" is
    /// demonstrable rather than asserted.
    pub connected_clients: u32,
}

/// A refused connection, naming **both** versions (R11).
///
/// One message has to be enough to diagnose the mismatch; a refusal that named
/// only the side that rejected would send the reader looking for the other.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ContractMismatch {
    pub client_version: u32,
    pub daemon_version: u32,
}

impl std::fmt::Display for ContractMismatch {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "contract version mismatch: client speaks {}, daemon speaks {}",
            self.client_version, self.daemon_version
        )
    }
}

// ---------------------------------------------------------------------------
// oxabl/impact
// ---------------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ImpactRequest {
    pub subject: Subject,
}

/// One file an impact answer names.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct AffectedFile {
    pub path: String,
    /// Where the file writes the reference, in its own bytes, so a jump-out opens
    /// the editor at the line that creates the dependency (KTD26).
    ///
    /// `None` is a real answer: a transitive include is named in an intermediate
    /// file, and a reference spliced in from an include has no offset in this one.
    /// A client opens the file at its start rather than inventing a position.
    pub span: Option<ByteSpan>,
}

/// The affected files that share one cause.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct AffectedGroup {
    pub cause: Cause,
    pub files: Vec<AffectedFile>,
}

/// A reference that named the subject and did not resolve.
///
/// Its own row in the answer, never folded into a resolved count. An impact answer
/// that absorbs these under-reports the blast radius while looking more confident.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct UnresolvedReference {
    /// The file that wrote the reference.
    pub file: String,
    /// Which question was asked.
    pub cause: Cause,
    /// The name as written.
    pub name: String,
    /// Why it did not resolve, in the engine's own vocabulary.
    pub reason: String,
    pub span: Option<ByteSpan>,
}

/// An impact answer.
///
/// Travels as [`Sourced<ImpactResponse>`](Sourced): the daemon refuses the
/// question outright when no include configuration resolves, because the empty
/// answer it could otherwise give is the same shape as the true answer for a file
/// nothing references (R22).
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ImpactResponse {
    pub subject: Subject,
    /// Affected files, one group per cause. Empty means nothing depends on the
    /// subject, which is an answer rather than a failure.
    pub groups: Vec<AffectedGroup>,
    /// References that named the subject and did not resolve. Kept out of every
    /// group and out of `direct_reference_count`.
    pub unresolved: Vec<UnresolvedReference>,
    /// Distinct files named across all groups.
    pub direct_reference_count: u32,
    /// The transitive closure of dependents — a distinct field from `groups`,
    /// because "files that mention this" and "files a compiler must touch again"
    /// are different numbers (R4).
    pub rebuild_set: Vec<String>,
    /// Which state the answer measured (R19).
    pub provenance: Provenance,
    /// The schema the answer was computed against (R17).
    pub schema: SchemaIdentity,
    /// How current the index is (R20).
    pub freshness: Freshness,
    /// A compile-time estimate. Unavailable until a build daemon exists to source
    /// one; explicitly so, never as a zero (R18, KTD6).
    pub estimated_build_seconds: Sourced<f64>,
    /// How long the daemon spent answering, so a client can separate its own
    /// render cost from the query's.
    pub query_millis: u64,
}

// ---------------------------------------------------------------------------
// oxabl/symbolSearch
// ---------------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SymbolSearchRequest {
    pub query: String,
    /// How many results the client will render. The daemon may return fewer.
    pub limit: u32,
}

/// What kind of thing a search result names.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SymbolKind {
    File,
    Class,
    Interface,
    Procedure,
    Function,
    Table,
    SharedVariable,
}

/// One searchable symbol.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SymbolRow {
    /// A stable identity for this row, unique within a response.
    ///
    /// A list row is keyed by this rather than by its position: an index key in a
    /// filtered or re-sorted list hands the previous row's state to whatever now
    /// occupies that slot (KTD24).
    pub id: String,
    /// The name as the source spells it, for display and for match highlighting.
    pub name: String,
    pub kind: SymbolKind,
    /// The file that declares it, when one does. A table has none.
    pub file: Option<String>,
    pub span: Option<ByteSpan>,
    /// What to ask an impact query about when this row is chosen.
    pub subject: Subject,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SymbolSearchResponse {
    /// Matching symbols. An empty list is an answer, not an error.
    pub symbols: Vec<SymbolRow>,
    /// How many matched before `limit` was applied, so a client can say "showing
    /// 50 of 900" rather than implying it showed everything.
    pub total_matches: u32,
}

// ---------------------------------------------------------------------------
// oxabl/freshness and oxabl/reindex
// ---------------------------------------------------------------------------

/// Freshness takes no arguments.
///
/// A braced struct rather than a unit struct, so `{}` and an omitted or null
/// `params` all deserialize. `deserialize_unit_struct` forwards to
/// `deserialize_unit`, which accepts only `null` and *rejects* `{}` — the shape
/// every caller already sends. The handler substitutes an empty object for a null
/// before deserializing, which is where the tolerance lives.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct FreshnessRequest {}

/// How current the dependency graph is.
///
/// Travels as [`Sourced<FreshnessResponse>`](Sourced) for the reason
/// [`ImpactResponse`] does. A workspace that resolves no include path has no
/// graph to be fresh about, and every [`IndexState`] here would misreport it —
/// `Ready` most of all (R6, R22).
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct FreshnessResponse {
    pub freshness: Freshness,
    pub schema: SchemaIdentity,
    pub provenance: Provenance,
}

/// Reindex is an explicit act, never a filesystem watcher (KTD7).
///
/// Takes no arguments, and is a braced struct for the reason
/// [`FreshnessRequest`] is: a unit struct would accept `null` and reject `{}`,
/// which inverts the tolerance instead of adding it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct ReindexRequest {}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ReindexResponse {
    pub freshness: Freshness,
    /// How long the pass took, which is the cold-start number worth tracking.
    pub pass_millis: u64,
    /// Estimated heap bytes owned by the completed reverse graph.
    pub graph_bytes: u64,
}

// ---------------------------------------------------------------------------
// oxabl/tools and oxabl/tool
// ---------------------------------------------------------------------------

/// A question an agent asks about ABL code, with its arguments.
///
/// One definition for every client that offers these questions to an agent (the
/// MCP server, an editor's language model tools), so the tool logic lives in the
/// daemon once and a client only adapts the wire. The tag is the tool's name, as
/// `oxabl/tools` lists it, and the other members are its arguments. An unknown tool,
/// a missing argument or an argument of another type fails to deserialize.
///
/// A `path` is absolute, or relative to the workspace root. A `line` and a `column`
/// are 1-based, and the column counts characters (Unicode scalar values) of the line.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "tool", rename_all = "snake_case", deny_unknown_fields)]
pub enum ToolCall {
    /// The diagnostics of one file, or of the workspace when `path` is absent.
    Check { path: Option<String> },
    /// Where the name at a position is declared.
    Definition {
        path: String,
        line: u32,
        column: u32,
    },
    /// Where the name at a position is used, across the workspace.
    References {
        path: String,
        line: u32,
        column: u32,
        include_declaration: Option<bool>,
    },
    /// What the name or keyword at a position is.
    Hover {
        path: String,
        line: u32,
        column: u32,
    },
    /// The declarations of one file, nested.
    Outline { path: String },
    /// The workspace symbols whose name matches `query`: contains it, or with
    /// `exact` is it (case is ignored).
    WorkspaceSymbols {
        query: String,
        limit: Option<u32>,
        exact: Option<bool>,
    },
    /// The database effects of one program, as `oxabl explain` gives them.
    Explain { path: String, line: Option<u32> },
    /// The compilation unit of one file after preprocessing, as the parser reads it.
    Expand { path: String },
    /// The routines of the workspace that read, write or lock a database table.
    Effects { table: String, limit: Option<u32> },
    /// The statements that touch a database table, unit by unit, and what the
    /// workspace pass cannot see (`oxabl/tableUsage`).
    TableUsage { table: String, limit: Option<u32> },
    /// The statements that name one field of a table, with their places
    /// (`oxabl/fieldUsage`).
    FieldUsage {
        table: String,
        field: String,
        limit: Option<u32>,
    },
    /// What the searches of the workspace do to each index of a table
    /// (`oxabl/indexUsage`).
    IndexUsage { table: String },
    /// The structural difference of two schemas: each side is a `.df` file or a
    /// folder of `.df` files below the workspace root. `renames` is a rename
    /// file in the form of `prodict/dump_inc.p`.
    SchemaDiff {
        a: String,
        b: String,
        renames: Option<String>,
        /// Compare two folders database by database (`db diff --databases`).
        #[serde(default, skip_serializing_if = "Option::is_none")]
        databases: Option<bool>,
    },
    /// What changes in the findings of the code if the schema changes this way
    /// (`oxabl/whatIf`): the text of a delta `.df`, and the new texts of
    /// configured schema files.
    WhatIf {
        delta: Option<String>,
        files: Option<Vec<ProposedFile>>,
        /// The databases that `delta` changes, with two or more databases.
        #[serde(
            default,
            rename = "deltaDatabases",
            skip_serializing_if = "Option::is_none"
        )]
        delta_databases: Option<Vec<String>>,
    },
}

/// The answer to an `oxabl/tool` request.
///
/// `text` is bounded: when the daemon left something out to stay inside the
/// bound, it says so in the text and sets `truncated`. `is_error` marks a question
/// the daemon could not answer (a file that cannot be read, an analysis that
/// failed): the text says why, and the agent reads it as the answer.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ToolResult {
    pub text: String,
    pub truncated: bool,
    pub is_error: bool,
}

// ---------------------------------------------------------------------------
// oxabl/tableUsage, oxabl/fieldUsage and oxabl/indexUsage
// ---------------------------------------------------------------------------

/// A span in a file that a usage answer names.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct UsagePlace {
    #[serde(serialize_with = "path_text")]
    pub path: PathBuf,
    pub span: ByteSpan,
    /// The path is an include file of the root that the row belongs to.
    pub include: bool,
}

/// What `oxabl/tableUsage` asks for.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TableUsageRequest {
    /// A table name as the schema resolves it: exact, else a unique prefix.
    pub table: String,
    /// The database of the table, with two or more databases.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub database: Option<String>,
    /// The `next` of the answer before, to read the next page of the same pass.
    #[serde(default)]
    pub cursor: Option<String>,
    /// Units a page holds: 200 when absent, at most 1000.
    #[serde(default)]
    pub limit: Option<u32>,
}

/// How a search found its records.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct AccessUsage {
    /// `index`, `table-scan`, `rowid` or `unknown`.
    pub kind: String,
    pub index: Option<String>,
    /// Why the model chose the index.
    pub reason: Option<String>,
    pub tie: Option<String>,
    /// The search reads the whole index.
    pub whole: bool,
    /// Why the model names no index.
    pub unknown: Option<String>,
}

/// The fields of the buffer of one statement.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct FieldSetUsage {
    pub read: Vec<String>,
    pub written: Vec<String>,
    pub all_read: bool,
    pub all_written: bool,
    /// The fields an `EXCEPT` list leaves out of `all_written`.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub except: Vec<String>,
}

/// One statement that reads or writes the table.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct EffectUsage {
    /// The effect, or `names` for a name of the table that no statement on its
    /// records holds.
    pub operation: String,
    pub lock: Option<String>,
    pub read: Option<String>,
    pub shape: String,
    pub access: Option<AccessUsage>,
    pub fields: Option<FieldSetUsage>,
    pub place: UsagePlace,
    /// With two or more databases, how the statement names the table:
    /// `qualified`, `bound` or `unqualified`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub how: Option<String>,
    /// The written name abbreviates the table's.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub abbreviated: bool,
    /// A database with no file could hold the name.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub no_file: bool,
    /// The name is not known to mean this table.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub not_certain: bool,
}

/// The statements of one unit of one root file that touch the table.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct UnitUsage {
    #[serde(serialize_with = "path_text")]
    pub root: PathBuf,
    /// `main`, `procedure Recalc`.
    pub unit: String,
    pub effects: Vec<EffectUsage>,
}

/// A unit or file whose rows cannot show everything: it can touch any table.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct UsageUnknown {
    #[serde(serialize_with = "path_text")]
    pub root: PathBuf,
    pub unit: Option<String>,
    /// `dynamic`, `dynamic-field`, `skipped-statement`, `unexpanded-include`,
    /// `recovered-parse`, `unknown-table`, `ambiguous-table`, `too-complex`, `unplaced`,
    /// `unplaced-name`, `truncated`, or the words of a file that was not
    /// analysed.
    pub reason: String,
    pub place: Option<UsagePlace>,
}

/// The answer to `oxabl/tableUsage`. Travels as [`Sourced`].
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TableUsageResponse {
    pub schema: SchemaIdentity,
    pub freshness: Freshness,
    pub provenance: Provenance,
    /// The schema's spelling of the table, or `None` when it has no such table.
    pub table: Option<String>,
    pub units: Vec<UnitUsage>,
    /// Gaps of the workspace, at most 1000. A gap is never a use.
    pub unknowns: Vec<UsageUnknown>,
    pub total_unknowns: u32,
    /// Uses of a name that a database with no file could hold.
    #[serde(default, skip_serializing_if = "is_zero")]
    pub no_file_uses: u32,
    /// Uses of a name that is not known to mean this table.
    #[serde(default, skip_serializing_if = "is_zero")]
    pub not_certain_uses: u32,
    /// The cursor of the next page, when there is one.
    pub next: Option<String>,
    pub total_units: u32,
}

/// What `oxabl/fieldUsage` asks for.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct FieldUsageRequest {
    pub table: String,
    /// The database of the table, with two or more databases.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub database: Option<String>,
    /// A field name as the table resolves it: exact, else a unique prefix.
    pub field: String,
    #[serde(default)]
    pub cursor: Option<String>,
    /// Rows a page holds: 500 when absent, at most 2000.
    #[serde(default)]
    pub limit: Option<u32>,
}

/// One reference to a field, or a statement that covers it as part of a record.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct FieldUseRow {
    #[serde(serialize_with = "path_text")]
    pub root: PathBuf,
    pub unit: String,
    pub place: UsagePlace,
    pub write: bool,
    pub abbreviated: bool,
    /// The name as written; empty for a whole-record statement.
    pub written: String,
    pub whole_record: bool,
}

/// The answer to `oxabl/fieldUsage`. Travels as [`Sourced`].
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct FieldUsageResponse {
    pub schema: SchemaIdentity,
    pub freshness: Freshness,
    pub provenance: Provenance,
    pub table: Option<String>,
    /// The table's spelling of the field, or `None` when it has no such field.
    pub field: Option<String>,
    pub rows: Vec<FieldUseRow>,
    /// What the rows cannot show, one line for each kind of gap.
    pub gaps: Vec<String>,
    /// Uses of a name that a database with no file could hold.
    #[serde(default, skip_serializing_if = "is_zero")]
    pub no_file_uses: u32,
    /// Uses of a name that is not known to mean this table.
    #[serde(default, skip_serializing_if = "is_zero")]
    pub not_certain_uses: u32,
    pub next: Option<String>,
    pub total_rows: u32,
}

/// What `oxabl/indexUsage` asks for.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IndexUsageRequest {
    pub table: String,
    /// The database of the table, with two or more databases.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub database: Option<String>,
}

/// What the searches of the workspace do to one index.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IndexUsageRow {
    pub name: String,
    pub unique: bool,
    pub primary: bool,
    pub active: bool,
    pub word: bool,
    /// Known searches that chose the index.
    pub searches: u32,
    /// Of those, searches that read the whole index.
    pub whole: u32,
    /// No search chose it, with every search of the workspace known: no unknown
    /// search of the table and no gap can have chosen it. An unknown search is
    /// neither a use nor a non-use, so it makes this false.
    pub unused: bool,
    /// No known search chose it, but an unknown search or a gap can have: its
    /// use is not known. False when `unused` is true.
    #[serde(default)]
    pub use_unknown: bool,
    /// The index that makes this one redundant, as the lint rule DF008 decides.
    pub redundant_to: Option<String>,
}

/// One search of the table.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SearchUsage {
    #[serde(serialize_with = "path_text")]
    pub root: PathBuf,
    pub unit: String,
    pub place: UsagePlace,
    pub access: AccessUsage,
}

/// The answer to `oxabl/indexUsage`. Travels as [`Sourced`].
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IndexUsageResponse {
    pub schema: SchemaIdentity,
    pub freshness: Freshness,
    pub provenance: Provenance,
    pub table: Option<String>,
    pub indexes: Vec<IndexUsageRow>,
    /// Known searches, at most 2000.
    pub searches: Vec<SearchUsage>,
    /// Searches of the table whose index the model cannot name, and the gaps
    /// that can hold a search of any index, at most 2000.
    pub unknown: Vec<SearchUsage>,
    /// Uses of a name that a database with no file could hold.
    #[serde(default, skip_serializing_if = "is_zero")]
    pub no_file_uses: u32,
    /// Uses of a name that is not known to mean this table.
    #[serde(default, skip_serializing_if = "is_zero")]
    pub not_certain_uses: u32,
    /// A list was cut at its bound.
    pub truncated: bool,
}

// ---------------------------------------------------------------------------
// oxabl/relations
// ---------------------------------------------------------------------------

/// What `oxabl/relations` asks for.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct RelationsRequest {
    /// Only the relations that have this table on either side, as the schema
    /// resolves the name: exact, else a unique prefix. Absent: every relation.
    #[serde(default)]
    pub table: Option<String>,
}

/// One pair of fields of a relation.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct RelationPair {
    /// The field of the table the relation goes from.
    pub from: String,
    /// The field of the table that holds the key.
    pub to: String,
}

/// One piece of evidence of a relation.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct RelationEvidence {
    /// `of`, `join` or `name-match`.
    pub kind: String,
    /// The weight in per mille.
    pub weight: u16,
    /// The root file whose analysis read the place; absent for a name match.
    #[serde(default, serialize_with = "path_opt_text")]
    pub root: Option<PathBuf>,
    /// Where the join is written; absent for a name match.
    #[serde(default)]
    pub place: Option<UsagePlace>,
}

/// A relation between two tables.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct RelationRow {
    pub from: String,
    /// The table that holds the key.
    pub to: String,
    /// In the order of the key's fields.
    pub pairs: Vec<RelationPair>,
    /// The unique index of `to` that the pairs cover.
    pub key: String,
    /// In per mille: 1000 for a confirmed relation, 0 for a rejected one.
    pub confidence: u16,
    /// `inferred`, `confirmed` or `rejected`.
    pub state: String,
    /// At most 20, the strongest first.
    pub evidence: Vec<RelationEvidence>,
    /// All the evidence, kept or not.
    pub evidence_count: u32,
}

/// The answer to `oxabl/relations`. Travels as [`Sourced`].
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct RelationsResponse {
    pub schema: SchemaIdentity,
    pub freshness: Freshness,
    pub provenance: Provenance,
    /// The schema's spelling of the table that the request named, when it did
    /// and the schema has it.
    pub table: Option<String>,
    /// At most 5000, the most confident first.
    pub relations: Vec<RelationRow>,
    /// The relations of the answer before the cut.
    pub total: u32,
    /// The relations were cut at a bound: the answer's, or the inference's.
    pub truncated: bool,
    /// What the overrides file says that cannot be used.
    pub warnings: Vec<String>,
}

// ---------------------------------------------------------------------------
// oxabl/whatIf
// ---------------------------------------------------------------------------

/// The new text of a configured schema file.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ProposedFile {
    /// A file that `[workspace.schema]` names. Any other path is refused.
    #[serde(serialize_with = "path_text")]
    pub path: PathBuf,
    pub text: String,
}

/// What `oxabl/whatIf` asks for: the findings of the code under a schema that
/// the request proposes. The texts of `files` replace the configured files of
/// the same paths, and `delta` (the text of a `.df` of changes) is loaded after
/// all of them. The texts are at most 64 MiB together.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct WhatIfRequest {
    #[serde(default)]
    pub files: Vec<ProposedFile>,
    #[serde(default)]
    pub delta: Option<String>,
    /// The databases of the `delta` text, with two or more databases.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub delta_databases: Vec<String>,
    /// Roots analysed: 500 when absent, at most 5000. A root over the limit is
    /// listed in `notAnalysed`.
    #[serde(default)]
    pub limit: Option<u32>,
}

/// The schema that the proposal gives.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ProposedSchema {
    pub tables: u32,
    pub sequences: u32,
}

/// One difference between the current schema and the proposed one.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SchemaChangeRow {
    /// `table`, `field`, `index` or `sequence`.
    pub object: String,
    /// The name; a field or an index is `table.name`.
    pub name: String,
    /// `added`, `removed`, `renamed from <name>`, `changed`.
    pub change: String,
    /// The attributes that changed, as `KEYWORD old -> new`.
    pub attributes: Vec<String>,
}

/// A finding.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct DiagnosticRow {
    pub code: String,
    /// `error`, `warning`, `info` or `hint`.
    pub severity: String,
    pub message: String,
    /// In the file of the row, or in `path` when that is set.
    pub span: ByteSpan,
    /// The include file that holds the finding; absent for the root itself.
    #[serde(default, serialize_with = "path_opt_text")]
    pub path: Option<PathBuf>,
}

/// What one root gives under the two schemas.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct WhatIfFile {
    #[serde(serialize_with = "path_text")]
    pub path: PathBuf,
    /// Findings under the proposed schema that the current one lacks.
    pub added: Vec<DiagnosticRow>,
    /// Findings under the current schema that the proposed one lacks.
    pub removed: Vec<DiagnosticRow>,
    /// Why the root could not be compared. `added` and `removed` are then
    /// empty and mean nothing.
    pub failed: Option<String>,
}

/// The answer to `oxabl/whatIf`. Travels as [`Sourced`].
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct WhatIfResponse {
    /// The current schema.
    pub schema: SchemaIdentity,
    pub proposed: ProposedSchema,
    pub freshness: Freshness,
    pub provenance: Provenance,
    /// The differences of the two schemas, at most 1000.
    pub changes: Vec<SchemaChangeRow>,
    pub changes_truncated: bool,
    /// The roots that were analysed, in path order.
    pub files: Vec<WhatIfFile>,
    /// Files that the pass could not read in full: they can use a changed name
    /// and no analysis shows it.
    pub unanalysed: Vec<UsageUnknown>,
    /// Gaps of the usage rows that can hide a use of a changed table: a
    /// dynamic query, a field named at run time, a statement that was skipped.
    pub dynamic: Vec<UsageUnknown>,
    /// Roots over the request's limit, which no analysis covers.
    #[serde(default, serialize_with = "paths_text")]
    pub not_analysed: Vec<PathBuf>,
    /// The roots that the change affects, with the ones in `notAnalysed`.
    pub affected: u32,
    /// The roots in `files`.
    pub analysed: u32,
}

// ---------------------------------------------------------------------------
// oxabl/transactionBlocks
// ---------------------------------------------------------------------------

/// What `oxabl/transactionBlocks` asks for: one file.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TransactionBlocksRequest {
    pub path: PathBuf,
}

/// What a block of the transaction view is. A kind that the transaction
/// rules would not give is [`Unknown`](TransactionBlockKind::Unknown).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum TransactionBlockKind {
    Explicit,
    Implicit,
    ProcedureWide,
    Subtransaction,
    Unknown,
    BufferScope,
    TempTableBufferScope,
}

/// A database table that statements of a block lock.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TableLock {
    pub table: String,
    /// `share-lock` or `exclusive-lock`, the strongest of the block.
    pub lock: String,
}

/// A place in another file than the one asked about.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct FilePlace {
    pub path: PathBuf,
    /// In the bytes of `path`.
    pub span: ByteSpan,
}

/// One transaction block or buffer scope.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TransactionBlock {
    pub kind: TransactionBlockKind,
    /// The block, from its first to its last token.
    pub span: ByteSpan,
    /// The header of the block: up to its colon. The main block has its first
    /// token outside the routines.
    pub head_span: ByteSpan,
    /// The routines written inside `span`, which are not part of the block.
    #[serde(default)]
    pub excluded_spans: Vec<ByteSpan>,
    /// The header as one line, or the name of the routine.
    pub label: String,
    /// Why the block has this kind.
    pub reason: String,
    /// The statements of the block run in a transaction.
    pub in_transaction: bool,
    /// The first database update or `EXCLUSIVE-LOCK` read of an implicit
    /// transaction, when it is in this file.
    #[serde(default)]
    pub cause_span: Option<ByteSpan>,
    /// The cause, when another file wrote it: an include of this one, or, in a
    /// selected include context, an include inside this one. `cause_span` is
    /// then absent.
    #[serde(default)]
    pub cause_file: Option<FilePlace>,
    /// The index, in [`TransactionBlocksResponse::blocks`], of the closest
    /// block around this one. A buffer scope is never a parent.
    #[serde(default)]
    pub parent: Option<u32>,
    /// The tables that statements of the block lock. What called code locks
    /// is not listed.
    #[serde(default)]
    pub locks: Vec<TableLock>,
    /// The buffer of a buffer scope.
    #[serde(default)]
    pub buffer: Option<String>,
    /// The table of a buffer scope.
    #[serde(default)]
    pub table: Option<String>,
}

/// A buffer whose scope is not known.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct UnknownScope {
    pub buffer: String,
    pub table: String,
    pub temp_table: bool,
    pub reason: String,
}

/// The answer to `oxabl/transactionBlocks`. Travels as [`Sourced`].
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TransactionBlocksResponse {
    /// In source order; a block comes before the blocks inside it.
    pub blocks: Vec<TransactionBlock>,
    pub unknown_scopes: Vec<UnknownScope>,
    /// Why a line that no block covers is not known to be outside a
    /// transaction; absent when the file shows every answer.
    pub incomplete: Option<String>,
}

// ---------------------------------------------------------------------------
// Discovery (KTD20)
// ---------------------------------------------------------------------------

/// A running daemon's registration for one workspace root.
///
/// Written by the daemon, read by every client. A client that finds a registration
/// whose pid is dead treats it as absent and replaces it, so a crashed daemon never
/// leaves a client waiting (R9).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Registration {
    pub pid: u32,
    pub socket_path: String,
    /// The contract the running daemon speaks, so a client can see a mismatch
    /// before it connects rather than after.
    pub contract_version: u32,
    pub workspace_root: String,
    /// The version of the binary that runs the daemon. Empty in a registration
    /// written before contract 5, so an older daemon still parses and is seen as
    /// another build.
    #[serde(default)]
    pub daemon_version: String,
    /// The identity of the executable that runs the daemon: a hash of its bytes, in
    /// hex. Two builds with one version number have two identities. Empty when the
    /// daemon could not read its own executable.
    #[serde(default)]
    pub build: String,
    /// When the executable was written, in milliseconds since the Unix epoch, or 0
    /// when unknown. It orders two builds that have one version: a client replaces a
    /// daemon that is not newer than itself.
    #[serde(default)]
    pub build_modified_ms: u64,
}

/// The directory the daemon's registration, socket and lock live in.
///
/// # Why the runtime directory, and not the cache directory (R9)
///
/// `$XDG_RUNTIME_DIR` is the only location the XDG base directory specification
/// makes promises about that match what a socket and a lock need. The
/// specification requires it to be owned by the invoking user, to have mode
/// `0700`, to live on a local filesystem, to support file locking, and to be
/// removed when the user logs out. A cache directory promises none of those: it
/// may be a network mount, where advisory locking is unreliable and a lock that
/// cannot be trusted is worse than no lock, and it is expected to *persist*,
/// which is wrong for a socket that must not outlive the session that bound it.
///
/// The three remaining links are a fallback chain, not equals. Each is less
/// private than the one above it, and the last is shared with every user on the
/// machine. [`BaseDirSource::fallback_warning`] carries the warning the
/// specification requires on each of them.
///
/// The fallback does not hand back the privacy the runtime directory gives,
/// because privacy here is not taken on trust from the location. `oxabl_daemon`'s
/// registry creates the leaf at `0700` below a descriptor it verified, refuses a
/// directory whose owner or mode is not ours, and refuses a registration naming a
/// socket outside that verified directory — on the read path as well as the write
/// path, whichever link produced the base. Moving to the runtime directory removes
/// the shared parent; it does not remove the checks that make a shared parent
/// survivable.
///
/// # Why a bad value is refused rather than skipped (R16, R27)
///
/// A base-directory variable that is set to something unusable is a *detected
/// anomaly*, and falling through to the next link would answer it by silently
/// using a weaker location — which inverts the point of checking. So the chain is
/// entered only when a variable is unset or empty. A variable that is set and does
/// not name an absolute path is refused outright, naming the variable and the
/// value.
///
/// The value has to be absolute because it is a base directory for two processes,
/// not one. A relative value resolves against each *process's* current directory,
/// so a daemon started from one directory and a client started from another would
/// use two registries: the lock could not stop two daemons serving one workspace
/// root, and the client would get `ENOENT` connecting to a socket path that means
/// nothing where it stands. The specification says such a value is invalid; this
/// crate says so out loud rather than quietly moving on.
pub fn registration_dir() -> Result<ResolvedRegistrationDir, BaseDirRefused> {
    registration_dir_from(&BaseDirEnv::from_env())
}

/// Which link of the base-directory chain produced a registration directory.
///
/// Reported rather than inferred. A caller that needs to know whether it is on the
/// guaranteed location — to warn, or to say so in a diagnostic — must not have to
/// re-derive the chain to find out, because a second spelling of the chain is how
/// the two drift apart.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BaseDirSource {
    /// `$XDG_RUNTIME_DIR`: private, local, lock-capable, and session-scoped by
    /// specification. The first link with guarantees.
    RuntimeDir,
    /// `%LOCALAPPDATA%`, read on Windows only: the per-user, local profile
    /// directory, which a user's own access rules protect and which never roams.
    /// It is the guaranteed location there, so it is not a fallback.
    LocalAppData,
    /// `$XDG_CACHE_HOME`.
    CacheHome,
    /// `$HOME/.cache`.
    Home,
    /// The system temp directory, shared with every user on the machine.
    TempDir,
}

impl BaseDirSource {
    /// The environment variable this link reads, or `None` for the temp directory,
    /// which is resolved rather than named.
    pub fn variable(self) -> Option<&'static str> {
        match self {
            Self::RuntimeDir => Some("XDG_RUNTIME_DIR"),
            Self::LocalAppData => Some("LOCALAPPDATA"),
            Self::CacheHome => Some("XDG_CACHE_HOME"),
            Self::Home => Some("HOME"),
            Self::TempDir => None,
        }
    }

    /// Whether this link is a fallback rather than the guaranteed location.
    pub fn is_fallback(self) -> bool {
        !matches!(self, Self::RuntimeDir | Self::LocalAppData)
    }

    /// The warning the XDG specification requires when the runtime directory is
    /// unavailable, or `None` when it was used.
    ///
    /// Returned as text rather than printed: this crate depends on `serde` and
    /// nothing else, so it has no logger, and the layer that does have one gets to
    /// decide how often a polling client repeats itself. `oxabl_daemon`'s registry
    /// latches it to once per process.
    pub fn fallback_warning(self) -> Option<&'static str> {
        match self {
            Self::RuntimeDir | Self::LocalAppData => None,
            Self::CacheHome => Some(
                "XDG_RUNTIME_DIR is not set, so the daemon socket and lock are under \
                 XDG_CACHE_HOME instead. That location is not guaranteed to be local, \
                 private, or lock-capable, and it is not cleared at logout.",
            ),
            Self::Home => Some(
                "XDG_RUNTIME_DIR is not set, so the daemon socket and lock are under \
                 $HOME/.cache instead. That location is not guaranteed to be local, \
                 private, or lock-capable, and it is not cleared at logout.",
            ),
            Self::TempDir => Some(
                "neither XDG_RUNTIME_DIR nor a home directory is available, so the \
                 daemon socket and lock are under the shared temp directory. Its \
                 parent is writable by every user on this machine; the daemon still \
                 refuses any registration directory it does not own at mode 0700, so \
                 a planted one is refused rather than used.",
            ),
        }
    }
}

/// A registration directory, with the link of the chain that produced it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ResolvedRegistrationDir {
    pub path: PathBuf,
    pub source: BaseDirSource,
}

/// A base-directory variable that is set to something that is not a base directory.
///
/// Carries the variable and the value because the remedy is to change one of them,
/// and a message that names neither leaves the reader guessing which of three
/// variables is at fault.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BaseDirRefused {
    pub variable: &'static str,
    pub value: PathBuf,
}

impl std::fmt::Display for BaseDirRefused {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "refusing to use {} for the daemon registration directory: it is set to \
             {}, which is not an absolute path. A base directory is shared by the \
             daemon and every client, so a relative one would mean a different \
             registry per working directory. Set {} to an absolute path, or unset it \
             to fall back to the next location.",
            self.variable,
            self.value.display(),
            self.variable,
        )
    }
}

impl std::error::Error for BaseDirRefused {}

/// The base-directory values the chain reads, supplied rather than resolved.
///
/// The seam the fallback chain is tested through. Mutating the environment to test
/// a derivation makes the test race every other test in its binary, and this crate
/// refuses environment mutation outright — so the chain takes its inputs as values
/// and [`from_env`](Self::from_env) is the only place that reads the process.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct BaseDirEnv {
    pub runtime_dir: Option<std::ffi::OsString>,
    /// `%LOCALAPPDATA%`. [`from_env`](Self::from_env) reads it on Windows only, so
    /// a Unix process never takes this link; a test may set it on any system.
    pub local_app_data: Option<std::ffi::OsString>,
    pub cache_home: Option<std::ffi::OsString>,
    pub home: Option<std::ffi::OsString>,
    /// The system temp directory. `None` means the last link is unavailable, which
    /// only a test constructs.
    pub temp_dir: Option<PathBuf>,
}

impl BaseDirEnv {
    /// The values this process's environment holds.
    pub fn from_env() -> Self {
        Self {
            runtime_dir: std::env::var_os("XDG_RUNTIME_DIR"),
            local_app_data: if cfg!(windows) {
                std::env::var_os("LOCALAPPDATA")
            } else {
                None
            },
            cache_home: std::env::var_os("XDG_CACHE_HOME"),
            home: std::env::var_os("HOME"),
            temp_dir: Some(std::env::temp_dir()),
        }
    }
}

/// [`registration_dir`], over supplied values rather than the environment.
///
/// The chain itself, written once. Every link is `<base>/oxabl/daemon` except the
/// home link, which adds the `.cache` the XDG default spells out — `oxabl_daemon`'s
/// registry owns the last two components of whatever comes back, so the shape must
/// not gain a level without that constant gaining one too.
///
/// `XDG_RUNTIME_DIR` stays first on every system, so a test on Windows can
/// redirect the registry with it. The `LOCALAPPDATA` link comes next; only
/// Windows fills it, so on Unix the chain is the one it always was.
pub fn registration_dir_from(env: &BaseDirEnv) -> Result<ResolvedRegistrationDir, BaseDirRefused> {
    let links: [(BaseDirSource, &Option<std::ffi::OsString>, &Path); 4] = [
        (BaseDirSource::RuntimeDir, &env.runtime_dir, Path::new("")),
        (
            BaseDirSource::LocalAppData,
            &env.local_app_data,
            Path::new(""),
        ),
        (BaseDirSource::CacheHome, &env.cache_home, Path::new("")),
        (BaseDirSource::Home, &env.home, Path::new(".cache")),
    ];

    for (source, value, under) in links {
        let Some(named) = value.clone().filter(|value| !value.is_empty()) else {
            continue;
        };
        let base = PathBuf::from(named);
        if !base.is_absolute() {
            return Err(BaseDirRefused {
                // Every link that can fail names a variable; the temp directory is
                // the one that does not, and it is not in this loop.
                variable: source.variable().unwrap_or("the base directory"),
                value: base,
            });
        }
        return Ok(ResolvedRegistrationDir {
            path: base.join(under).join("oxabl").join("daemon"),
            source,
        });
    }

    let temp = env.temp_dir.clone().ok_or(BaseDirRefused {
        variable: "TMPDIR",
        value: PathBuf::new(),
    })?;
    Ok(ResolvedRegistrationDir {
        path: temp.join("oxabl").join("daemon"),
        source: BaseDirSource::TempDir,
    })
}

/// The longest socket path a Unix domain socket can carry.
///
/// `sun_path` is 108 bytes on Linux and the kernel needs the terminating NUL, so
/// 107 bytes are usable. This is the tighter of the two caps a registration name
/// has to respect; the other is the 255-byte filename limit most filesystems
/// impose.
pub const MAX_SOCKET_PATH: usize = 107;

/// The longest single filename most filesystems accept.
const MAX_FILE_NAME: usize = 255;

/// The registration file for `workspace_root`.
///
/// The root's path is flattened into the file name rather than hashed, so a human
/// debugging a stale registration can see which workspace it belongs to.
///
/// A hash would have to stay stable across builds to be usable at all, and no
/// hasher in `std` promises that — which is why the fallback below vendors FNV-1a
/// rather than reaching for one. `rustc-hash` would not do either: `FxHasher`
/// makes the same absence of a promise.
///
/// The flattened name is kept verbatim whenever it fits, so the common case is
/// exactly the readable name it always was. It stops fitting because a socket path
/// is capped at [`MAX_SOCKET_PATH`] and a filename at 255 bytes, and a deep
/// workspace root passes both — every separator costs a byte in the flattened name
/// just as it did in the original. A name that does not fit keeps its readable head
/// and carries a hash of the *whole* root, so two roots sharing a long prefix
/// cannot collide.
/// The naming rule, with the directory and the root supplied rather than resolved.
///
/// There is deliberately no convenience wrapper that resolves both for you.
/// Composing a registration path means resolving a base directory, which can be
/// refused, and canonicalising a root, which can fail — and a wrapper that hid
/// either would be the second spelling of a rule that must have one. The registry
/// composes it once; everything else calls this. Two spellings of one naming rule
/// is how they drift.
///
/// `workspace_root` must already be [`canonical_root`]. Passing a raw client
/// spelling is what made discovery lexical: the same tree reached through a symlink
/// flattened to a different name, so a client missed the running daemon and started
/// a second one on the same tree.
pub fn registration_path_in(dir: &Path, workspace_root: &Path) -> PathBuf {
    dir.join(format!("{}.json", registration_stem(dir, workspace_root)))
}

/// The spelling of a workspace root that the naming rule keys on.
///
/// One tree is one daemon, so the key has to be a property of the tree rather than
/// of how a client typed it. `dunce::canonicalize` resolves every symlink and removes
/// `.`, `..` and trailing separators, so `/home/dev/proj`, `/home/dev/proj/`,
/// `/home/dev/./proj` and a symlink pointing at it all produce one name — and
/// therefore one socket, one lock and one registration. It is `fs::canonicalize`
/// except on Windows, where it gives `C:\work\x` and not the verbatim
/// `\\?\C:\work\x`: the two spellings of one tree would key two daemons. It is the
/// function that `oxabl_common::canonical_path` calls, which this crate cannot depend on.
///
/// The handshake already resolves the root the same way before it opens a session
/// (R2, R26). This is the discovery half of that: without it, a client agrees with
/// the daemon about which session a root means only once it has found the daemon,
/// and it looks for the daemon under a different name.
///
/// Fails when the root does not exist. That is the honest answer — there is no
/// canonical name for a tree that is not there — and it is the same refusal the
/// handshake gives.
pub fn canonical_root(workspace_root: &Path) -> std::io::Result<PathBuf> {
    dunce::canonicalize(workspace_root).map_err(|error| {
        std::io::Error::new(
            error.kind(),
            format!(
                "cannot resolve the workspace root {}: {error}. The daemon keys its                  socket, lock and registration on a root's canonical path, so a root                  that is not on disk has no name to key on.",
                workspace_root.display()
            ),
        )
    })
}

/// The file-name stem for `workspace_root`: the flattened root, or a truncated
/// head plus a hash when the flattened form cannot fit.
fn registration_stem(dir: &Path, workspace_root: &Path) -> String {
    let flattened = flatten_root(workspace_root);

    let budget = stem_budget(dir);

    if flattened.len() <= budget {
        return flattened;
    }

    // `~` cannot occur in a flattened name — `flatten_root` emits `%` for a
    // separator and passes everything else through — so the marker is
    // unambiguous. The encoding is reversible only on the branch above, which is
    // exactly the branch a human reads.
    let suffix = format!("~{:016x}", fnv1a64(flattened.as_bytes()));
    let head = budget.saturating_sub(suffix.len());
    // The budget is a byte budget, so the head is taken in bytes and stopped at the
    // last character boundary that fits. Taking `head` *characters* instead spends
    // up to four bytes per character kept, which overflows `sun_path` on any root
    // written in a non-ASCII script — and `String` cannot be cut mid-character, so
    // there is no byte-slice shortcut here.
    let mut stem = String::with_capacity(budget);
    for character in flattened.chars() {
        if stem.len() + character.len_utf8() > head {
            break;
        }
        stem.push(character);
    }
    stem.push_str(&suffix);
    stem
}

/// The bytes a stem may use. On Unix the socket path is the tighter limit and is
/// derived from this name: `<dir>/<stem>.sock`. Windows binds no socket file; a
/// named pipe has its own name, see [`pipe_name_for`].
#[cfg(unix)]
fn stem_budget(dir: &Path) -> usize {
    let fixed = dir.as_os_str().len() + 1 + ".sock".len();
    MAX_SOCKET_PATH
        .saturating_sub(fixed)
        .min(MAX_FILE_NAME - ".json".len())
}

#[cfg(not(unix))]
fn stem_budget(_dir: &Path) -> usize {
    MAX_FILE_NAME - ".json".len()
}

/// FNV-1a, 64-bit, vendored.
///
/// Fully specified by a fixed offset basis and prime, so it is deterministic
/// across builds, platforms, and compiler versions permanently. That is the whole
/// requirement: a registration name that changed between builds would orphan every
/// running daemon.
fn fnv1a64(bytes: &[u8]) -> u64 {
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    for byte in bytes {
        hash ^= u64::from(*byte);
        hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
    }
    hash
}

/// The shortest name [`registration_stem`] can produce, plus the socket suffix:
/// the `~` marker, sixteen hex digits, and `.sock`. A directory that leaves less
/// room than this cannot be rescued by any workspace root.
const SHORTEST_SOCKET_NAME: usize = 1 + 16 + ".sock".len();

/// Which half of a too-long socket path is the one that overflowed (R21).
///
/// Stated rather than assumed, because the two have different remedies and only
/// one of them is under the user's control at the point the error is read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PathOverflow {
    /// The directory leaves too little room for even the shortest name the naming
    /// rule can emit. No workspace root fits under it.
    Directory { bytes: usize },
    /// The directory has room to spare, so the name — and therefore the workspace
    /// root it was derived from — is what does not fit.
    WorkspaceName { bytes: usize },
}

/// A socket path that cannot fit in `sun_path`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PathTooLong {
    pub path: PathBuf,
    pub length: usize,
    pub limit: usize,
    /// Which component actually overflowed, so the message can name it.
    pub overflow: PathOverflow,
}

impl std::fmt::Display for PathTooLong {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "the daemon socket path is {} bytes and the limit is {}: {}. ",
            self.length,
            self.limit,
            self.path.display(),
        )?;
        match &self.overflow {
            PathOverflow::Directory { bytes } => write!(
                f,
                "Its directory alone consumes {bytes} bytes, so no registration name \
                 fits under it — use a shorter XDG_RUNTIME_DIR, or, when that is not \
                 set, a shorter TMPDIR or other base directory."
            ),
            PathOverflow::WorkspaceName { bytes } => write!(
                f,
                "Its directory has room; the {bytes}-byte name derived from the \
                 workspace root is what does not fit — serve a shorter workspace root."
            ),
        }
    }
}

impl std::error::Error for PathTooLong {}

/// Whether `path` fits in a Unix socket address.
///
/// Measured in bytes, which is what `sun_path` counts. Checked before a bind and
/// before a registration is written, so the report names the limit, the path, and
/// the component that overflowed — rather than surfacing as a bare `ENAMETOOLONG`
/// from the kernel, or as a registration naming a socket no daemon can bind.
///
/// The naming rule budgets a *derived* path against this limit, so a derived path
/// fails only when the directory itself is too deep. A caller may also hand over a
/// socket path it built itself, and then the name is the plausible cause — which is
/// why the failure classifies rather than assumes.
pub fn check_socket_path_fits(path: &Path) -> Result<(), PathTooLong> {
    let length = path.as_os_str().len();
    if length <= MAX_SOCKET_PATH {
        return Ok(());
    }
    let dir_bytes = path.parent().map_or(0, |dir| dir.as_os_str().len());
    let name_bytes = path.file_name().map_or(0, |name| name.len());
    let overflow = if dir_bytes + 1 + SHORTEST_SOCKET_NAME > MAX_SOCKET_PATH {
        PathOverflow::Directory { bytes: dir_bytes }
    } else {
        PathOverflow::WorkspaceName { bytes: name_bytes }
    };
    Err(PathTooLong {
        path: path.to_path_buf(),
        length,
        limit: MAX_SOCKET_PATH,
        overflow,
    })
}

/// Flatten a path into one file-name component, reversibly enough to read.
///
/// Separators become `%`, and a literal `%` is doubled so the encoding cannot
/// collide: `/a/b` and `%a%b` must not be the same registration.
#[cfg(unix)]
fn flatten_root(root: &Path) -> String {
    let mut out = String::new();
    for byte in root.to_string_lossy().chars() {
        match byte {
            '/' | '\\' => out.push('%'),
            '%' => out.push_str("%%"),
            other => out.push(other),
        }
    }
    if out.is_empty() {
        out.push('%');
    }
    out
}

/// The Windows form of the flattened root: 16 hex digits of the FNV-1a hash of
/// [`windows_root_key`]. A readable name is not possible there: `:` and `?` are
/// not legal in a file name, and the case of a drive letter is not part of the
/// identity of a tree. `C:\Work`, `c:\work`, `\\?\C:\work` and `C:/work/` give one
/// name.
#[cfg(not(unix))]
fn flatten_root(root: &Path) -> String {
    flatten_root_windows(&root.to_string_lossy())
}

/// [`flatten_root`] for a Windows canonical root, as a function of its text so a
/// test runs on every system.
pub fn flatten_root_windows(canonical_root: &str) -> String {
    let name = format!(
        "{:016x}",
        fnv1a64(windows_root_key(canonical_root).as_bytes())
    );
    assert_eq!(name.len(), 16);
    assert!(name.bytes().all(|byte| byte.is_ascii_hexdigit()));
    name
}

/// The name of the named pipe of one user's daemon for one workspace root:
/// `\\.\pipe\oxabl-<user hash>-<directory hash>-<root hash>`.
///
/// The user hash is FNV-1a of the user's SID text, so two users on one machine
/// never share a pipe name. The directory hash is FNV-1a of the registration
/// directory's [`windows_root_key`]: on Unix the socket sits inside that
/// directory, so two registration directories (a test that sets
/// `XDG_RUNTIME_DIR`) have two sockets for one root, and the pipe must keep that
/// rule. The root hash is FNV-1a of the root's [`windows_root_key`], so the
/// spelling of a drive letter or a verbatim prefix does not make a second daemon
/// for one tree. The name has a fixed length well under the 256 characters that a
/// pipe name may have.
pub fn pipe_name_for(user_sid: &str, registration_dir: &Path, canonical_root: &Path) -> String {
    let user = fnv1a64(user_sid.as_bytes());
    let dir = fnv1a64(windows_root_key(&registration_dir.to_string_lossy()).as_bytes());
    let root = fnv1a64(windows_root_key(&canonical_root.to_string_lossy()).as_bytes());
    let name = format!(r"\\.\pipe\oxabl-{user:016x}-{dir:016x}-{root:016x}");
    assert!(name.len() < PIPE_NAME_MAX);
    name
}

/// The longest name of a named pipe, with its `\\.\pipe\` prefix.
const PIPE_NAME_MAX: usize = 256;

/// The identity of a Windows root, as text: no verbatim prefix, `\` for every
/// separator, no trailing separator (a drive root keeps one: `c:\`), and ASCII
/// lower case. Windows compares a path in this way, so two spellings with one key
/// are one tree.
///
/// The case folding is ASCII-only. A non-ASCII name keeps its case here, so two
/// spellings of one such name are one tree only when the canonical on-disk spelling
/// from `oxabl_common::canonical_path` gives both.
///
/// This crate cannot use `oxabl_common`, which has the same rule for a path
/// prefix test (`strip_verbatim_prefix_str`); a test here pins the cases.
fn windows_root_key(root: &str) -> String {
    let mut key = root.replace('/', "\\").to_ascii_lowercase();
    let simple = if let Some(unc) = key.strip_prefix(r"\\?\unc\") {
        (!unc.is_empty() && !unc.starts_with('\\')).then(|| format!(r"\\{unc}"))
    } else if let Some(local) = key.strip_prefix(r"\\?\") {
        let bytes = local.as_bytes();
        let drive = bytes.first().is_some_and(u8::is_ascii_lowercase)
            && bytes.get(1) == Some(&b':')
            && matches!(bytes.get(2), None | Some(b'\\'));
        drive.then(|| local.to_string())
    } else {
        None
    };
    if let Some(simple) = simple {
        key = simple;
    }
    while key.ends_with('\\') {
        key.pop();
    }
    if key.len() == 2 && key.ends_with(':') {
        key.push('\\');
    }
    key
}

#[cfg(test)]
mod tests {
    use super::*;

    fn roundtrip<T>(value: &T) -> T
    where
        T: Serialize + for<'de> Deserialize<'de>,
    {
        let json = serde_json::to_string(value).expect("serialises");
        serde_json::from_str(&json).expect("deserialises")
    }

    /// An absolute path on this system: `/x` on Unix, `C:\x` on Windows, where
    /// a path with no drive is not absolute.
    fn abs(path: &str) -> PathBuf {
        match cfg!(windows) {
            true => PathBuf::from(format!("C:{}", path.replace('/', "\\"))),
            false => PathBuf::from(path),
        }
    }

    fn abs_os(path: &str) -> std::ffi::OsString {
        abs(path).into_os_string()
    }

    fn freshness() -> Freshness {
        Freshness {
            state: IndexState::Stale { changed_files: 3 },
            indexed_files: 14_015,
            unanalysed_files: 2,
            unresolved_ratio: 0.07,
            unnameable_edges: 0,
            last_pass_millis: Sourced::Available { value: 41_000 },
        }
    }

    fn schema() -> SchemaIdentity {
        SchemaIdentity {
            revision: 4,
            table_count: 812,
            loaded: true,
        }
    }

    fn tree_table() -> SchemaTreeTable {
        let span = ByteSpan { start: 4, end: 12 };
        SchemaTreeTable {
            name: "Customer".to_string(),
            declared: true,
            label: Some("Client".to_string()),
            description: None,
            dump_name: Some("cust".to_string()),
            area: Some("Data".to_string()),
            hidden: false,
            frozen: false,
            category: None,
            multitenant: false,
            keep_default_area: false,
            buffer_pool: None,
            encryption: None,
            cipher_name: None,
            triggers: vec![SchemaTreeTrigger {
                event: "CREATE".to_string(),
                procedure: Some("crcust.p".to_string()),
                overridable: false,
                crc: None,
            }],
            fields: vec![SchemaTreeField {
                name: "CustNum".to_string(),
                data_type: Some("integer".to_string()),
                extent: None,
                format: Some(">>>>9".to_string()),
                label: None,
                initial: Some("0".to_string()),
                mandatory: true,
                description: None,
                decimals: None,
                case_sensitive: false,
                help: None,
                order: Some(10),
                column_label: None,
                lob_area: None,
                lob_bytes: None,
                lob_size: None,
                clob_codepage: None,
                clob_collation: None,
                clob_type: None,
                triggers: Vec::new(),
                span,
                attributes: vec![SchemaAttributeRef {
                    name: "FORMAT".to_string(),
                    keyword: span,
                    value: Some(ByteSpan { start: 20, end: 28 }),
                }],
            }],
            indexes: vec![SchemaTreeIndex {
                name: "CustNum".to_string(),
                unique: true,
                primary: true,
                word: false,
                inactive: false,
                is_local: false,
                description: None,
                fields: vec![SchemaTreeIndexField {
                    name: "CustNum".to_string(),
                    ascending: true,
                    abbreviated: false,
                }],
                span,
                attributes: Vec::new(),
            }],
            span,
            attributes: Vec::new(),
        }
    }

    fn impact_response() -> ImpactResponse {
        ImpactResponse {
            subject: Subject::File {
                path: "/proj/base.i".to_string(),
            },
            groups: vec![AffectedGroup {
                cause: Cause::DirectInclude,
                files: vec![
                    AffectedFile {
                        path: "/proj/one.p".to_string(),
                        span: Some(ByteSpan { start: 0, end: 8 }),
                    },
                    AffectedFile {
                        path: "/proj/two.p".to_string(),
                        span: None,
                    },
                ],
            }],
            unresolved: vec![UnresolvedReference {
                file: "/proj/three.p".to_string(),
                cause: Cause::DirectInclude,
                name: "base.i".to_string(),
                reason: "absent_from_workspace".to_string(),
                span: None,
            }],
            direct_reference_count: 2,
            rebuild_set: vec!["/proj/base.i".to_string(), "/proj/one.p".to_string()],
            provenance: Provenance::WorkingTree {
                editor_clients: 1,
                unsaved_buffers: 2,
            },
            schema: schema(),
            freshness: freshness(),
            estimated_build_seconds: Sourced::unavailable("no build daemon"),
            query_millis: 12,
        }
    }

    // Every request and response type round-trips unchanged.
    // A single-database message is the message of before: a field of two or
    // more databases is on the wire only when it is set.
    #[test]
    fn a_field_of_two_databases_is_on_the_wire_only_when_set() {
        let single = Subject::Table {
            name: "acct".to_string(),
            database: None,
        };
        assert_eq!(
            serde_json::to_string(&single).expect("serialises"),
            r#"{"kind":"table","name":"acct"}"#
        );
        let multi = Subject::Sequence {
            name: "seqab".to_string(),
            database: Some("dba".to_string()),
        };
        assert_eq!(
            serde_json::to_string(&multi).expect("serialises"),
            r#"{"kind":"sequence","name":"seqab","database":"dba"}"#
        );
        assert_eq!(roundtrip(&multi), multi);

        let what_if = serde_json::to_value(WhatIfRequest::default()).expect("serialises");
        assert!(what_if.get("deltaDatabases").is_none(), "{what_if}");
        let request: IndexUsageRequest =
            serde_json::from_str(r#"{"table":"acct"}"#).expect("deserialises");
        assert_eq!(request.database, None);
        assert_eq!(
            serde_json::to_string(&request).expect("serialises"),
            r#"{"table":"acct"}"#
        );
    }

    #[test]
    fn every_wire_type_round_trips() {
        let handshake = HandshakeRequest::new(ClientKind::Desktop, "/proj");
        assert_eq!(roundtrip(&handshake), handshake);

        let accepted = HandshakeResponse {
            contract_version: CONTRACT_VERSION,
            workspace_root: "/proj".to_string(),
            daemon_version: "0.1.0".to_string(),
            connected_clients: 2,
        };
        assert_eq!(roundtrip(&accepted), accepted);

        let mismatch = ContractMismatch {
            client_version: 1,
            daemon_version: 2,
        };
        assert_eq!(roundtrip(&mismatch), mismatch);

        let impact_request = ImpactRequest {
            subject: Subject::Table {
                name: "customer".to_string(),
                database: None,
            },
        };
        assert_eq!(roundtrip(&impact_request), impact_request);

        let impact = impact_response();
        assert_eq!(roundtrip(&impact), impact);

        let search = SymbolSearchRequest {
            query: "calc".to_string(),
            limit: 50,
        };
        assert_eq!(roundtrip(&search), search);

        let results = SymbolSearchResponse {
            symbols: vec![SymbolRow {
                id: "class:/proj/orders/calc.cls:orders.calc".to_string(),
                name: "orders.calc".to_string(),
                kind: SymbolKind::Class,
                file: Some("/proj/orders/calc.cls".to_string()),
                span: Some(ByteSpan { start: 6, end: 17 }),
                subject: Subject::File {
                    path: "/proj/orders/calc.cls".to_string(),
                },
            }],
            total_matches: 900,
        };
        assert_eq!(roundtrip(&results), results);

        let fresh = FreshnessResponse {
            freshness: freshness(),
            schema: schema(),
            provenance: Provenance::Disk,
        };
        assert_eq!(roundtrip(&fresh), fresh);

        let reindex = ReindexResponse {
            freshness: freshness(),
            pass_millis: 40_100,
            graph_bytes: 8_000_000,
        };
        assert_eq!(roundtrip(&reindex), reindex);

        let registration = Registration {
            pid: 4242,
            socket_path: "/run/oxabl.sock".to_string(),
            contract_version: CONTRACT_VERSION,
            workspace_root: "/proj".to_string(),
            daemon_version: "0.5.11".to_string(),
            build: "0123456789abcdef".to_string(),
            build_modified_ms: 1_700_000_000_000,
        };
        assert_eq!(roundtrip(&registration), registration);
    }

    // The contract version is compared by value, not by matching a string shape.
    // A superseded answer must be legible as not-current from the wire alone
    // (R6). A client that only knew `ready` and `stale` would have to guess, and
    // the safe guess is the wrong one.
    #[test]
    fn a_superseded_state_names_its_cause_and_never_reads_as_ready() {
        let superseded = IndexState::Superseded {
            cause: StalenessCause::BuffersMoved,
            attempts: 4,
        };
        assert_eq!(roundtrip(&superseded), superseded);
        assert_ne!(superseded, IndexState::Ready);

        let json = serde_json::to_value(&superseded).expect("serialises");
        assert_eq!(json["state"], "superseded");
        assert_eq!(json["cause"], "buffers_moved");
        assert_eq!(json["attempts"], 4);

        // Every cause is a distinct wire name, so a client can route on the one
        // it received rather than on prose. The two rule changes do not collapse
        // into the buffer case: neither settles on its own (R3).
        for (cause, name) in [
            (StalenessCause::SchemaChanged, "schema_changed"),
            (
                StalenessCause::ConfigurationChanged,
                "configuration_changed",
            ),
        ] {
            let state = IndexState::Superseded { cause, attempts: 4 };
            assert_eq!(roundtrip(&state), state);
            assert_ne!(state, IndexState::Ready);
            assert_ne!(state, superseded);
            assert_eq!(
                serde_json::to_value(&state).expect("serialises")["cause"],
                name
            );
        }
    }

    #[test]
    fn the_contract_version_is_a_number_compared_by_value() {
        let older = HandshakeRequest {
            contract_version: CONTRACT_VERSION - 1,
            client: ClientKind::Editor,
            workspace_root: "/proj".to_string(),
        };
        assert_ne!(older.contract_version, CONTRACT_VERSION);
        let mismatch = ContractMismatch {
            client_version: older.contract_version,
            daemon_version: CONTRACT_VERSION,
        };
        let rendered = mismatch.to_string();
        assert!(
            rendered.contains(&older.contract_version.to_string())
                && rendered.contains(&CONTRACT_VERSION.to_string()),
            "a refusal must name both versions, got {rendered}"
        );
    }

    // An unknown method is an explicit case, not a failure to read the message.
    #[test]
    fn an_unknown_method_is_its_own_case() {
        assert_eq!(Method::from_name(method::IMPACT), Method::Impact);
        assert!(Method::from_name(method::IMPACT).is_known());

        let future = Method::from_name("oxabl/somethingNewer");
        assert_eq!(future, Method::Unknown("oxabl/somethingNewer".to_string()));
        assert!(!future.is_known());
        assert_eq!(future.name(), "oxabl/somethingNewer");
    }

    // Every method name round-trips through the classifier.
    #[test]
    fn every_method_name_classifies_back_to_itself() {
        for name in [
            method::HANDSHAKE,
            method::IMPACT,
            method::SYMBOL_SEARCH,
            method::FRESHNESS,
            method::REINDEX,
            method::TOOLS,
            method::TOOL,
            method::SCHEMA_TREE,
            method::TABLE_USAGE,
            method::FIELD_USAGE,
            method::INDEX_USAGE,
            method::RELATIONS,
            method::WHAT_IF,
            method::TRANSACTION_BLOCKS,
        ] {
            assert!(Method::from_name(name).is_known(), "{name}");
            assert_eq!(Method::from_name(name).name(), name);
        }
    }

    #[test]
    fn a_usage_request_and_place_use_camel_case_names() {
        let request: TableUsageRequest = serde_json::from_value(
            serde_json::json!({"table": "customer", "cursor": "3:200", "limit": 5}),
        )
        .unwrap();
        assert_eq!(request.cursor.as_deref(), Some("3:200"));
        // The cursor and the limit are optional.
        let bare: FieldUsageRequest =
            serde_json::from_value(serde_json::json!({"table": "t", "field": "f"})).unwrap();
        assert_eq!((bare.cursor, bare.limit), (None, None));
        let place = UsagePlace {
            path: abs("/w/inc/a.i"),
            span: ByteSpan { start: 1, end: 4 },
            include: true,
        };
        let row = FieldUseRow {
            root: abs("/w/a.p"),
            unit: "main".to_string(),
            place: place.clone(),
            write: true,
            abbreviated: true,
            written: "Cu".to_string(),
            whole_record: false,
        };
        let json = serde_json::to_value(&row).unwrap();
        assert_eq!(json["wholeRecord"], serde_json::json!(false));
        assert_eq!(json["place"]["include"], serde_json::json!(true));
        assert_eq!(roundtrip(&row), row);
        let index = IndexUsageRow {
            name: "x".to_string(),
            unique: false,
            primary: false,
            active: true,
            word: false,
            searches: 1,
            whole: 0,
            unused: false,
            use_unknown: true,
            redundant_to: Some("y".to_string()),
        };
        assert_eq!(
            serde_json::to_value(&index).unwrap()["redundantTo"],
            serde_json::json!("y")
        );
    }

    #[test]
    fn a_relations_answer_uses_camel_case_names() {
        let request: RelationsRequest = serde_json::from_value(serde_json::json!({})).unwrap();
        assert_eq!(request.table, None);
        let row = RelationRow {
            from: "ordhead".to_string(),
            to: "customer".to_string(),
            pairs: vec![RelationPair {
                from: "CustNum".to_string(),
                to: "CustNum".to_string(),
            }],
            key: "CustNum".to_string(),
            confidence: 800,
            state: "inferred".to_string(),
            evidence: vec![
                RelationEvidence {
                    kind: "of".to_string(),
                    weight: 600,
                    root: Some(abs("/w/a.p")),
                    place: Some(UsagePlace {
                        path: abs("/w/a.p"),
                        span: ByteSpan { start: 1, end: 4 },
                        include: false,
                    }),
                },
                RelationEvidence {
                    kind: "name-match".to_string(),
                    weight: 500,
                    root: None,
                    place: None,
                },
            ],
            evidence_count: 2,
        };
        let json = serde_json::to_value(&row).unwrap();
        assert_eq!(json["evidenceCount"], serde_json::json!(2));
        assert_eq!(json["evidence"][1]["root"], serde_json::Value::Null);
        assert_eq!(roundtrip(&row), row);
    }

    #[test]
    fn a_schema_tree_response_round_trips() {
        let response = SchemaTreeResponse {
            schema: schema(),
            answer: SchemaTreeAnswer::Tree(SchemaTreeView {
                config: Some(abs("/proj/oxabl.toml")),
                databases: vec![SchemaTreeDatabase {
                    name: "sports".to_string(),
                    logical_name: None,
                    path: abs("/proj/db/sports.df"),
                    complete: true,
                    problems: vec![SchemaTreeProblem {
                        severity: "error".to_string(),
                        code: "SCHEMA0001".to_string(),
                        message: "bad".to_string(),
                        span: Some(ByteSpan { start: 1, end: 2 }),
                    }],
                    tables: vec![tree_table()],
                    sequences: vec![SchemaTreeSequence {
                        name: "NextCust".to_string(),
                        initial: Some(1),
                        increment: Some(1),
                        min_value: Some(1),
                        max_value: None,
                        cycle_on_limit: false,
                        span: ByteSpan { start: 40, end: 48 },
                        attributes: Vec::new(),
                    }],
                }],
                directories: vec![abs("/proj/db")],
                reason: None,
                warnings: Vec::new(),
            }),
        };
        assert_eq!(roundtrip(&response), response);
        let json = serde_json::to_value(&response).expect("serialises");
        assert_eq!(json["answer"]["kind"], "tree");
        assert_eq!(
            json["answer"]["databases"][0]["tables"][0]["fields"][0]["attributes"][0]["name"],
            "FORMAT"
        );
        assert_eq!(
            json["answer"]["databases"][0]["tables"][0]["span"],
            serde_json::json!({"start": 4, "end": 12})
        );
        assert!(
            json["answer"]["databases"][0]["tables"][0]
                .get("range")
                .is_none()
        );

        let one = SchemaTreeResponse {
            schema: schema(),
            answer: SchemaTreeAnswer::Table(Some(SchemaTableAnswer {
                database: SchemaTableDatabase {
                    name: "sports".to_string(),
                    logical_name: None,
                    path: abs("/proj/db/sports.df"),
                    complete: true,
                },
                table: tree_table(),
            })),
        };
        assert_eq!(roundtrip(&one), one);
        assert_eq!(
            serde_json::to_value(&one).expect("serialises")["answer"]["kind"],
            "table"
        );

        let missing = SchemaTreeResponse {
            schema: schema(),
            answer: SchemaTreeAnswer::Table(None),
        };
        assert_eq!(roundtrip(&missing), missing);
        assert_eq!(
            serde_json::to_value(&missing).expect("serialises")["answer"]["table"],
            serde_json::Value::Null
        );
    }

    #[test]
    fn a_schema_tree_request_defaults_to_the_whole_tree_without_attributes() {
        let request: SchemaTreeRequest =
            serde_json::from_value(serde_json::json!({})).expect("an empty request");
        assert_eq!(request, SchemaTreeRequest::default());
        let one: SchemaTreeRequest = serde_json::from_value(serde_json::json!({
            "table": {"database": "/proj/db/sports.df", "table": "Customer"}
        }))
        .expect("a table request");
        assert_eq!(
            one.table,
            Some(SchemaTableQuery {
                database: PathBuf::from("/proj/db/sports.df"),
                logical_name: None,
                table: "Customer".to_string(),
            })
        );
        assert!(!one.attributes);
    }

    #[test]
    fn a_tool_call_is_its_name_and_its_arguments() {
        let call: ToolCall = serde_json::from_value(serde_json::json!({
            "tool": "definition", "path": "a.p", "line": 3, "column": 7
        }))
        .expect("a definition call");
        assert_eq!(
            call,
            ToolCall::Definition {
                path: "a.p".to_string(),
                line: 3,
                column: 7
            }
        );
        assert_eq!(roundtrip(&call), call);
        let check: ToolCall = serde_json::from_value(serde_json::json!({"tool": "check"}))
            .expect("a workspace check");
        assert_eq!(check, ToolCall::Check { path: None });
    }

    #[test]
    fn a_tool_call_with_a_wrong_shape_is_refused() {
        for bad in [
            serde_json::json!({"tool": "nope"}),
            serde_json::json!({"tool": "definition", "path": "a.p", "line": 3}),
            serde_json::json!({"tool": "definition", "path": "a.p", "line": "3", "column": 1}),
            serde_json::json!({"tool": "outline", "path": "a.p", "extra": true}),
            serde_json::json!({"path": "a.p"}),
        ] {
            assert!(
                serde_json::from_value::<ToolCall>(bad.clone()).is_err(),
                "{bad} must not deserialize"
            );
        }
    }

    // An unavailable value carries a reason and offers no default, so it cannot be
    // rendered as a zero by accident.
    #[test]
    fn an_unavailable_value_carries_a_reason_and_no_default() {
        let missing: Sourced<f64> = Sourced::unavailable("no build daemon");
        assert_eq!(missing.value(), None);
        assert_eq!(missing.reason(), Some("no build daemon"));

        let json = serde_json::to_value(&missing).expect("serialises");
        assert_eq!(json["state"], "unavailable");
        assert_eq!(json["reason"], "no build daemon");
        assert!(
            json.get("value").is_none(),
            "an unavailable value must carry no value field, got {json}"
        );

        let present = Sourced::Available { value: 1.5f64 };
        assert_eq!(present.value(), Some(&1.5));
        assert_eq!(present.reason(), None);
    }

    // Two workspace roots get two registration files, and the flattening cannot
    // collide a path with its own encoding.
    #[test]
    fn a_registration_path_is_per_root_and_collision_free() {
        let dir = Path::new("/run/user/1000/oxabl/daemon");
        let one = registration_path_in(dir, Path::new("/home/dev/alpha"));
        let two = registration_path_in(dir, Path::new("/home/dev/beta"));
        assert_ne!(one, two);
        assert_eq!(one.parent(), two.parent());

        assert_ne!(
            registration_path_in(dir, Path::new("/a/b")),
            registration_path_in(dir, Path::new("%a%b")),
            "a literal percent must not encode to a separator"
        );
    }

    // A short root keeps the readable name it always had. Pinned so a later
    // refactor cannot start hashing everything and cost the debuggability the
    // flattening exists for.
    #[cfg(unix)]
    #[test]
    fn a_short_root_keeps_its_readable_name() {
        let dir = Path::new("/home/dev/.cache/oxabl/daemon");
        let path = registration_path_in(dir, Path::new("/home/dev/alpha"));
        assert_eq!(
            path.file_name().unwrap().to_string_lossy(),
            "%home%dev%alpha.json"
        );
    }

    // A root deep enough to overflow `sun_path` still yields a socket path that
    // fits. The budget is computed against the socket, so the registration name is
    // what has to give.
    #[test]
    fn a_deep_root_yields_a_socket_path_that_fits() {
        let dir = Path::new("/home/dev/.cache/oxabl/daemon");
        let root = PathBuf::from(format!("/home/dev/{}", "nested/".repeat(40)));
        let registration = registration_path_in(dir, &root);
        let socket = registration.with_extension("sock");

        assert!(
            socket.as_os_str().len() <= MAX_SOCKET_PATH,
            "socket path is {} bytes: {}",
            socket.as_os_str().len(),
            socket.display()
        );
        assert!(check_socket_path_fits(&socket).is_ok());
    }

    // A root whose components are multi-byte still yields a socket path that
    // fits. The budget is a byte budget, so a name truncated by character count
    // overflows it by as much as three bytes per character kept.
    #[test]
    fn a_deep_multibyte_root_yields_a_socket_path_that_fits() {
        let dir = Path::new("/home/dev/.cache/oxabl/daemon");
        let root = PathBuf::from(format!("/home/dev/{}", "проект/".repeat(40)));
        let registration = registration_path_in(dir, &root);
        let socket = registration.with_extension("sock");

        assert!(
            socket.as_os_str().len() <= MAX_SOCKET_PATH,
            "socket path is {} bytes: {}",
            socket.as_os_str().len(),
            socket.display()
        );
        assert!(check_socket_path_fits(&socket).is_ok());
        assert!(
            registration.file_name().unwrap().len() <= MAX_FILE_NAME,
            "registration name is {} bytes",
            registration.file_name().unwrap().len()
        );
    }

    // Two deep roots sharing a long prefix must not collide. Truncation alone
    // would map them to one name, which is the whole reason the hash covers the
    // untruncated root rather than the truncated head.
    #[test]
    fn two_deep_roots_sharing_a_prefix_do_not_collide() {
        let dir = Path::new("/home/dev/.cache/oxabl/daemon");
        let prefix = "a".repeat(200);
        let one = registration_path_in(dir, &PathBuf::from(format!("/{prefix}/one")));
        let two = registration_path_in(dir, &PathBuf::from(format!("/{prefix}/two")));

        assert_ne!(one, two, "a shared prefix must not become a shared name");
        for path in [&one, &two] {
            assert!(path.with_extension("sock").as_os_str().len() <= MAX_SOCKET_PATH);
        }
    }

    // The hash is a fixed specification, not whatever the toolchain provides. A
    // value that moved between builds would orphan every running daemon.
    #[test]
    fn the_vendored_hash_matches_the_fnv1a_specification() {
        // The published FNV-1a 64-bit vector for "a".
        assert_eq!(fnv1a64(b"a"), 0xaf63_dc4c_8601_ec8c);
        assert_eq!(fnv1a64(b""), 0xcbf2_9ce4_8422_2325);
    }

    // A registration directory long enough to exhaust the budget is reported with
    // the limit and the path, rather than as a bare kernel error at bind time. The
    // directory it measures is the failing path's own, not the ambient one.
    #[test]
    fn an_unusable_directory_is_reported_with_the_limit() {
        let dir = PathBuf::from(format!("/{}", "d".repeat(200)));
        let socket = registration_path_in(&dir, Path::new("/proj")).with_extension("sock");

        let error = check_socket_path_fits(&socket).expect_err("this cannot fit");
        assert_eq!(error.limit, MAX_SOCKET_PATH);
        assert!(error.length > MAX_SOCKET_PATH);
        assert_eq!(
            error.overflow,
            PathOverflow::Directory {
                bytes: dir.as_os_str().len()
            }
        );
        let rendered = error.to_string();
        assert!(rendered.contains("limit is 107"), "got {rendered}");
        assert!(
            rendered.contains(&dir.as_os_str().len().to_string()),
            "the failing path's own directory must be measured, got {rendered}"
        );
    }

    // A name too long for a directory that is itself fine blames the name, and so
    // the workspace root it was derived from — not the directory, which no shorter
    // XDG_CACHE_HOME would rescue.
    #[test]
    fn a_root_that_cannot_fit_is_blamed_rather_than_the_directory() {
        let dir = Path::new("/c/oxabl/daemon");
        let socket = dir.join(format!("{}.sock", "r".repeat(200)));

        let error = check_socket_path_fits(&socket).expect_err("this cannot fit");
        assert_eq!(
            error.overflow,
            PathOverflow::WorkspaceName { bytes: 205 },
            "a directory this short cannot be the cause"
        );
        let rendered = error.to_string();
        assert!(
            rendered.contains("workspace root"),
            "the message must name the root, got {rendered}"
        );
        assert!(
            !rendered.contains("XDG_RUNTIME_DIR"),
            "a shorter base directory is not the remedy here, got {rendered}"
        );
    }

    // The runtime directory wins whenever it is set, because it is the only link
    // whose privacy, locality and lock support are specified rather than hoped for.
    #[test]
    fn the_runtime_directory_is_preferred_over_every_other_link() {
        let resolved = registration_dir_from(&BaseDirEnv {
            runtime_dir: Some(abs_os("/run/user/1000")),
            local_app_data: Some(abs_os("/home/dev/AppData/Local")),
            cache_home: Some(abs_os("/home/dev/.cache")),
            home: Some(abs_os("/home/dev")),
            temp_dir: Some(abs("/tmp")),
        })
        .expect("an absolute runtime directory is usable");

        assert_eq!(
            resolved.path,
            abs("/run/user/1000/oxabl/daemon"),
            "the socket and lock must live under the runtime directory"
        );
        assert_eq!(resolved.source, BaseDirSource::RuntimeDir);
        assert!(!resolved.source.is_fallback());
        assert_eq!(
            resolved.source.fallback_warning(),
            None,
            "the guaranteed location is not a fallback and must not warn"
        );
    }

    // Each link down the chain is taken only when the one above it names nothing,
    // and each one warns, because each one gives up a guarantee the specification
    // made about the link above.
    #[test]
    fn the_fallback_chain_is_ordered_and_every_link_below_the_first_warns() {
        let cases = [
            (
                BaseDirEnv {
                    cache_home: Some(abs_os("/home/dev/.cache")),
                    home: Some(abs_os("/home/dev")),
                    temp_dir: Some(abs("/tmp")),
                    ..BaseDirEnv::default()
                },
                "/home/dev/.cache/oxabl/daemon",
                BaseDirSource::CacheHome,
            ),
            (
                BaseDirEnv {
                    home: Some(abs_os("/home/dev")),
                    temp_dir: Some(abs("/tmp")),
                    ..BaseDirEnv::default()
                },
                "/home/dev/.cache/oxabl/daemon",
                BaseDirSource::Home,
            ),
            (
                BaseDirEnv {
                    temp_dir: Some(abs("/tmp")),
                    ..BaseDirEnv::default()
                },
                "/tmp/oxabl/daemon",
                BaseDirSource::TempDir,
            ),
        ];

        for (env, expected, source) in cases {
            let resolved = registration_dir_from(&env).expect("a usable fallback");
            assert_eq!(resolved.path, abs(expected));
            assert_eq!(resolved.source, source);
            assert!(resolved.source.is_fallback());
            let warning = resolved
                .source
                .fallback_warning()
                .expect("every fallback link warns, as the specification requires");
            assert!(
                warning.contains("XDG_RUNTIME_DIR") || warning.contains("runtime"),
                "the warning must say which guarantee was given up, got {warning}"
            );
        }
    }

    // An unset or empty variable names nothing, so the chain moves on. This is the
    // only way the chain is entered (R27).
    #[test]
    fn an_empty_variable_is_the_same_as_an_unset_one() {
        let resolved = registration_dir_from(&BaseDirEnv {
            runtime_dir: Some("".into()),
            cache_home: Some(abs_os("/home/dev/.cache")),
            ..BaseDirEnv::default()
        })
        .expect("an empty runtime directory names nothing");

        assert_eq!(resolved.source, BaseDirSource::CacheHome);
    }

    // A variable that is *set* to something unusable is a detected anomaly, and the
    // answer to a detected anomaly is never to quietly use a weaker location (R27).
    // The chain below it is fully usable here, so nothing but the refusal policy
    // could produce this result.
    #[test]
    fn a_relative_base_directory_is_refused_rather_than_skipped_or_resolved() {
        for relative in ["cache", ".cache", "sub/dir", "./cache", "../cache"] {
            let refused = registration_dir_from(&BaseDirEnv {
                runtime_dir: Some(relative.into()),
                local_app_data: Some("/home/dev/AppData/Local".into()),
                cache_home: Some("/home/dev/.cache".into()),
                home: Some("/home/dev".into()),
                temp_dir: Some(PathBuf::from("/tmp")),
            })
            .expect_err("a relative base directory must be refused");

            assert_eq!(refused.variable, "XDG_RUNTIME_DIR");
            assert_eq!(refused.value, PathBuf::from(relative));
            let rendered = refused.to_string();
            assert!(
                rendered.contains("XDG_RUNTIME_DIR") && rendered.contains(relative),
                "the refusal must name the variable and the value, got {rendered}"
            );
        }
    }

    // The refusal is per-variable, not only for the first link: a cache directory
    // that is set to a relative path is refused too, rather than falling through to
    // the home directory.
    #[test]
    fn a_relative_value_in_a_lower_link_is_refused_the_same_way() {
        let refused = registration_dir_from(&BaseDirEnv {
            cache_home: Some("relative/cache".into()),
            home: Some("/home/dev".into()),
            temp_dir: Some(PathBuf::from("/tmp")),
            ..BaseDirEnv::default()
        })
        .expect_err("a relative cache directory must be refused");

        assert_eq!(refused.variable, "XDG_CACHE_HOME");
    }

    // The composition over the real environment is two lines with no branch of its
    // own, but it is what every caller actually reaches, so its shape is pinned.
    // Read, never mutated: `set_var` races every other test in this binary.
    #[test]
    fn the_ambient_environment_resolves_to_an_absolute_oxabl_daemon_directory() {
        let resolved = registration_dir().expect("this machine's environment is usable");
        assert!(
            resolved.path.ends_with("oxabl/daemon"),
            "registrations must live under an oxabl/daemon directory, got {:?}",
            resolved.path
        );
        assert!(resolved.path.is_absolute(), "got {:?}", resolved.path);
    }

    // One tree is one name, however a client spelled it. This is the discovery half
    // of one-session-per-root: without it a client reaching the tree through a
    // symlink derives a different socket path and starts a second daemon on it.
    #[cfg(unix)]
    #[test]
    fn one_tree_canonicalises_to_one_registration_name_however_it_is_spelled() {
        let dir = Path::new("/run/user/1000/oxabl/daemon");
        let tree = tempfile::tempdir().expect("a temporary workspace root");
        let direct = canonical_root(tree.path()).expect("the root exists");

        let link = tree.path().parent().expect("a parent").join(format!(
            "link-to-{}",
            tree.path().file_name().unwrap().to_string_lossy()
        ));
        std::os::unix::fs::symlink(tree.path(), &link).expect("a symlink to the root");
        let through_link = canonical_root(&link).expect("the link resolves");
        let _ = std::fs::remove_file(&link);

        let trailing = canonical_root(&tree.path().join("")).expect("a trailing separator");
        let dotted = canonical_root(&tree.path().join(".")).expect("a dot component");

        for spelling in [&through_link, &trailing, &dotted] {
            assert_eq!(
                registration_path_in(dir, spelling),
                registration_path_in(dir, &direct),
                "every spelling of one tree must name one registration"
            );
        }
    }

    // A root that is not on disk has no canonical name, and the refusal says so
    // rather than keying on the string the client typed.
    #[test]
    fn a_root_that_is_not_on_disk_is_refused_with_its_path_named() {
        let missing = Path::new("/nonexistent-oxabl-root-b9f1c2");
        let error = canonical_root(missing).expect_err("this root does not exist");
        assert!(
            error.to_string().contains("nonexistent-oxabl-root-b9f1c2"),
            "the refusal must name the root, got {error}"
        );
    }

    // On Windows the per-user local profile directory is the guaranteed location,
    // below the runtime override that tests use and above every cache link.
    #[test]
    fn the_local_app_data_link_comes_after_the_runtime_directory_and_does_not_warn() {
        let local = BaseDirEnv {
            local_app_data: Some(abs_os("/Users/dev/AppData/Local")),
            cache_home: Some(abs_os("/home/dev/.cache")),
            home: Some(abs_os("/home/dev")),
            temp_dir: Some(abs("/tmp")),
            ..BaseDirEnv::default()
        };
        let resolved = registration_dir_from(&local).expect("an absolute LOCALAPPDATA is usable");
        assert_eq!(resolved.path, abs("/Users/dev/AppData/Local/oxabl/daemon"));
        assert_eq!(resolved.source, BaseDirSource::LocalAppData);
        assert_eq!(resolved.source.variable(), Some("LOCALAPPDATA"));
        assert!(!resolved.source.is_fallback());
        assert_eq!(resolved.source.fallback_warning(), None);

        let redirected = registration_dir_from(&BaseDirEnv {
            runtime_dir: Some(abs_os("/run/user/1000")),
            ..local
        })
        .expect("a runtime override is usable");
        assert_eq!(redirected.source, BaseDirSource::RuntimeDir);
    }

    // The process environment fills the LOCALAPPDATA link on Windows only, so a
    // Unix process that has the variable set keeps its chain.
    #[test]
    fn only_windows_reads_local_app_data_from_the_environment() {
        let env = BaseDirEnv::from_env();
        if cfg!(windows) {
            assert!(env.local_app_data.is_some(), "Windows sets LOCALAPPDATA");
        } else {
            assert_eq!(env.local_app_data, None);
        }
    }

    // A relative LOCALAPPDATA is refused like every other base directory.
    #[test]
    fn a_relative_local_app_data_is_refused_naming_the_variable() {
        let refused = registration_dir_from(&BaseDirEnv {
            local_app_data: Some("AppData".into()),
            temp_dir: Some(PathBuf::from("/tmp")),
            ..BaseDirEnv::default()
        })
        .expect_err("a relative base directory must be refused");
        assert_eq!(refused.variable, "LOCALAPPDATA");
    }

    // One tree is one registration stem, whatever the case of its drive letter, the
    // separators, a trailing separator or a verbatim prefix.
    #[test]
    fn spellings_of_one_windows_root_flatten_to_one_stem() {
        let one = flatten_root_windows(r"C:\Work\App");
        for spelling in [
            r"c:\work\app",
            r"C:/Work/App",
            r"C:\Work\App\",
            r"\\?\C:\Work\App",
            r"\\?\c:\WORK\app\",
        ] {
            assert_eq!(flatten_root_windows(spelling), one, "{spelling}");
        }
        assert_ne!(flatten_root_windows(r"C:\Work\App2"), one);
        assert_ne!(flatten_root_windows(r"D:\Work\App"), one);
        assert_ne!(flatten_root_windows(r"C:\Work"), one);
    }

    #[test]
    fn a_windows_stem_is_16_hex_digits_that_a_file_name_can_hold() {
        for root in [
            r"C:\Work\App",
            r"\\?\UNC\server\share\app",
            r"\\server\share\app",
            &format!(r"C:\{}", "d".repeat(400)),
            "\u{c4}\u{e4} 100%",
            "",
        ] {
            let stem = flatten_root_windows(root);
            assert_eq!(stem.len(), 16, "{root}");
            assert!(stem.bytes().all(|byte| byte.is_ascii_hexdigit()), "{stem}");
        }
    }

    // A verbatim UNC path and its simple spelling are one tree; a verbatim path
    // that is neither a drive nor a share keeps its prefix, as it names another
    // place.
    #[test]
    fn a_verbatim_prefix_does_not_make_a_second_windows_root() {
        assert_eq!(
            flatten_root_windows(r"\\?\UNC\Server\Share\a"),
            flatten_root_windows(r"\\server\share\a")
        );
        assert_ne!(
            flatten_root_windows(r"\\?\Volume{1}\a"),
            flatten_root_windows(r"Volume{1}\a")
        );
        assert_ne!(
            flatten_root_windows(r"\\server\share"),
            flatten_root_windows(r"C:\server\share")
        );
    }

    const DIR: &str = r"C:\Users\x\AppData\Local\oxabl\daemon";

    #[test]
    fn a_pipe_name_has_a_fixed_shape_and_a_length_under_the_limit() {
        let sid = "S-1-5-21-1004336348-1177238915-682003330-1000";
        let dir = Path::new(DIR);
        let name = pipe_name_for(sid, dir, Path::new(r"C:\Work\App"));
        let hashes = name
            .strip_prefix(r"\\.\pipe\oxabl-")
            .expect("the pipe name starts with the pipe namespace");
        let parts: Vec<&str> = hashes.split('-').collect();
        assert_eq!(parts.len(), 3, "{name}");
        assert_eq!(parts[0], format!("{:016x}", fnv1a64(sid.as_bytes())));
        assert_eq!(parts[1], flatten_root_windows(DIR));
        assert_eq!(parts[2], flatten_root_windows(r"C:\Work\App"));
        assert!(name.len() < 256, "{name}");

        let long = format!(r"C:\{}", "d\\".repeat(500));
        assert_eq!(pipe_name_for(sid, dir, Path::new(&long)).len(), name.len());
        assert_eq!(pipe_name_for(sid, Path::new(&long), dir).len(), name.len());
    }

    #[test]
    fn a_pipe_name_tells_users_apart_and_ignores_the_spelling_of_the_root() {
        let dir = Path::new(DIR);
        let one = pipe_name_for("S-1-5-21-1", dir, Path::new(r"C:\Work\App"));
        assert_ne!(
            one,
            pipe_name_for("S-1-5-21-2", dir, Path::new(r"C:\Work\App"))
        );
        assert_ne!(
            one,
            pipe_name_for("S-1-5-21-1", dir, Path::new(r"C:\Work\Other"))
        );
        for spelling in [r"c:\work\app", r"\\?\C:\WORK\APP", r"C:\Work\App\"] {
            assert_eq!(
                one,
                pipe_name_for("S-1-5-21-1", dir, Path::new(spelling)),
                "{spelling}"
            );
        }
    }

    #[test]
    fn a_pipe_name_tells_registration_directories_apart() {
        let root = Path::new(r"C:\Work\App");
        let one = pipe_name_for("S-1-5-21-1", Path::new(DIR), root);
        let other = pipe_name_for(
            "S-1-5-21-1",
            Path::new(r"C:\Temp\.tmpAb\oxabl\daemon"),
            root,
        );
        assert_ne!(one, other, "two directories are two pipes for one root");
        for spelling in [
            r"c:\users\X\appdata\local\oxabl\daemon\",
            r"\\?\C:\Users\x\AppData\Local\oxabl\daemon",
        ] {
            assert_eq!(
                one,
                pipe_name_for("S-1-5-21-1", Path::new(spelling), root),
                "{spelling}"
            );
        }
    }
}
