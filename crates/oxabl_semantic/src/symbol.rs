//! Symbol table.
//!
//! A [`Symbol`] is a declaration's identity. Symbols live in an arena keyed
//! by [`SymbolId`] and are referenced from the scope tree (by scope) and the
//! reference side table (by lookup site). Display casing is reconstructed
//! from the declaration span at diagnostic time rather than stored on the
//! symbol — saves 24 bytes per entry and eliminates one atom-to-string
//! conversion on the hot path.

use std::sync::Arc;

use bitflags::bitflags;
use oxabl_ast::NodeId;
use oxabl_common::VirtualSpan;
use oxabl_lexer::oxabl_atom::OxablAtom;
use rustc_hash::{FxHashMap, FxHashSet};
use smallvec::SmallVec;

use crate::builtin::{BuiltinMemberId, BuiltinTypeId};
use crate::{
    CallParam, ImportContext, IndexName, IndexedFileId, MemberParam, NamespaceId, ResolvedType,
    ScopeId, UnresolvedReason,
};

/// Dense arena index for a symbol.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SymbolId(u32);

impl SymbolId {
    #[inline]
    pub const fn new(n: u32) -> Self {
        SymbolId(n)
    }

    #[inline]
    pub const fn raw(self) -> u32 {
        self.0
    }
}

/// Kind of symbol. Mirrors the parser's declaration variants at the
/// granularity the semantic layer cares about.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolKind {
    Variable,
    Parameter,
    Property,
    /// Field of a temp-table defined in this file, or a schema-table field
    /// synthesized by the resolve pass on first reference. Synthesized
    /// schema-field symbols carry `declaration: NodeId::DUMMY`, a
    /// schema-derived `data_type`, and are never inserted into the scope
    /// tree — they are reachable only through `references` entries.
    Field,
    TempTable,
    Buffer,
    Stream,
    Frame,
    /// A static widget (`DEFINE BUTTON`, `DEFINE BROWSE`, ...).
    Widget,
    Event,
    Procedure,
    Function,
    Class,
    Interface,
    /// System handles and pseudo-variables (e.g. `SESSION`, `THIS-OBJECT`).
    /// Seeded by `crate::builtins`.
    BuiltIn,
    /// Dataset, data-source — tracked enough for duplicate detection and
    /// dump output, but with no declared type.
    Dataset,
    DataSource,
    /// A database sequence from the loaded schema, synthesized on first
    /// reference like a schema field.
    Sequence,
}

bitflags! {
    /// Bitset of modifier flags attached to a [`Symbol`]. Kept in a single
    /// `u32` — cheap to clone, to compare, and to serialize.
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
    pub struct SymbolFlags: u32 {
        const NO_UNDO          = 1 << 0;
        const STATIC           = 1 << 1;
        const ABSTRACT         = 1 << 2;
        const FINAL            = 1 << 3;
        const OVERRIDE         = 1 << 4;
        const PARAM_INPUT      = 1 << 5;
        const PARAM_OUTPUT     = 1 << 6;
        const PARAM_INPUT_OUT  = 1 << 7;
        const PARAM_RETURN     = 1 << 8;
        const SHARED           = 1 << 9;
        const NEW_SHARED       = 1 << 10;
        const NEW_GLOBAL_SHARED = 1 << 11;
        const PRIVATE          = 1 << 12;
        const PROTECTED        = 1 << 13;
        const PUBLIC           = 1 << 14;
        const PACKAGE_PRIVATE  = 1 << 15;
        /// Incomplete FUNCTION declaration (FORWARD / IN handle / MAP TO).
        /// Cleared when a later full definition in the same scope merges into
        /// this symbol (#69).
        const PROTOTYPE        = 1 << 16;
        /// Resolve-computed usage facts (not declaration modifiers): set on a
        /// block-hoisted variable (one recorded in `SymbolTable::block_defined`)
        /// when it is referenced from *outside* its defining block. Consumed by
        /// the `block-var-used-outside` lint (LINT0005) to distinguish the
        /// "may still hold its default value" hazard (read outside, never
        /// written outside) from a deliberate cross-block assignment.
        const READ_OUTSIDE_BLOCK  = 1 << 17;
        const WRITE_OUTSIDE_BLOCK = 1 << 18;
        /// Resolve-computed usage fact (not a declaration modifier): set when
        /// the symbol is passed as a *write-back* argument (`OUTPUT`,
        /// `INPUT-OUTPUT`, `RETURN`) to a `RUN` — i.e. a callee writes into
        /// this variable. Consumed by `unused-variable` (LINT0002) to skip the
        /// false positive where a call site must supply an out-param it never
        /// reads, and available to the planned "written via OUTPUT but never
        /// read" dead-store advisory (#125). `RETURN` is accepted defensively —
        /// the AST models the direction, but `parse_run_arguments` does not
        /// currently produce it for a `RUN` argument, so only `OUTPUT` and
        /// `INPUT-OUTPUT` are reachable from real source today.
        ///
        /// Intentional stopgap: once CFG def-use records land (#126) this
        /// becomes a def-site attribute and the standalone flag can be folded
        /// in and removed.
        const PASSED_AS_OUTPUT_ARG = 1 << 19;
        /// Declaration shape fact: set on a parameter declared as
        /// `TABLE FOR <tt>` or `DATASET FOR <ds>`. Such a parameter *names* a
        /// temp-table or dataset rather than holding a handle value, so every
        /// reference to the name resolves through `NamespaceId::Buffers` (or to
        /// the `DEFINE DATASET` symbol) and lands on that declaration — never
        /// on this symbol. This symbol's own `read_count` is therefore
        /// meaningless by construction: it is permanently zero no matter how
        /// heavily the table is used.
        ///
        /// Not set for `TABLE-HANDLE` / `DATASET-HANDLE`, whose names really
        /// are handle values that collect their own reads, nor for a plain
        /// `AS HANDLE` parameter. Consumers must not treat "typed HANDLE" as a
        /// proxy for this flag, or they lose genuine unused-handle-parameter
        /// findings. Consumed by `unused-variable` (LINT0002), which redirects
        /// the read-count question to the backing table symbol.
        ///
        /// Intentional stopgap, like [`Self::PASSED_AS_OUTPUT_ARG`]: once CFG
        /// def-use records land (#126) the redirect becomes a def-use query and
        /// this flag can be folded in and removed.
        const PARAM_TABLE_LIKE = 1 << 20;
        /// Resolve-computed usage fact: the symbol's name appeared inside a
        /// statement form the parser recognizes but does not model
        /// (`StatementKind::Skipped` — `PUT`, `UPDATE`, `ENABLE`, `EXPORT`,
        /// embedded SQL, …). Those statements credit no reads and no writes, so
        /// this symbol's `read_count` / `write_count` describe only part of what
        /// the code does.
        ///
        /// This is a *distrust* marker, not an access record: the counts are
        /// left exact on purpose, so consumers can tell "provably unused" from
        /// "not fully judged". Consumed by `unused-variable` (LINT0002),
        /// `assigned-but-never-read` (LINT0006) and `block-var-used-outside`
        /// (LINT0005), all three through the one shared `is_skipped` predicate,
        /// as a reason not to fire.
        ///
        /// Coarse by construction: the mark is per-symbol and file-wide, so a
        /// genuine dead store early in a file becomes unjudgeable because of an
        /// `ENABLE` mention nine hundred lines later. That is the real cost of
        /// the lexical fallback, and it is why the retirement path matters.
        ///
        /// Unlike [`Self::PASSED_AS_OUTPUT_ARG`] and [`Self::PARAM_TABLE_LIKE`],
        /// this bit is **not** waiting on #126's CFG def-use records. It drains
        /// incrementally: head-parsing an unmodelled form makes its dispatch site
        /// stop emitting `Skipped`, and this flag's population shrinks with no
        /// change to the resolve pass or to any rule. That work is tracked by
        /// the head-parsing issue (#136); the flag retires when only `FORM`,
        /// embedded SQL, `EDITING:` bodies and option tails still reach it.
        const TOUCHED_BY_UNMODELLED_STATEMENT = 1 << 21;
        /// The variable a `CATCH` header names. ABL requires the name even when
        /// the handler only cares about the error's type, so never reading it
        /// is not a defect.
        const CATCH_VARIABLE = 1 << 22;
        /// Synthesized from a member of another class: inherited, or reached
        /// through the class. Other files may use it, so the unused-symbol rules
        /// skip it.
        const INHERITED = 1 << 23;
    }
}

/// One supertype named in a `CLASS` or `INTERFACE` header, recorded by the
/// declare pass **as written and where written**.
///
/// The span is the load-bearing half: a later diagnostic about a parent no file
/// declares has to point at the name in the header, and by the time the resolve
/// pass discovers the miss the AST node is long behind it. The name is an
/// [`IndexName`] rather than a bare atom because that is what the workspace
/// index is keyed by, and because it keeps the source casing the index needs to
/// derive a file path from — folding here and re-spelling later is not possible.
#[derive(Debug, Clone)]
pub struct SupertypeRef {
    /// The supertype as the header spelled it, folded for identity.
    pub name: IndexName,
    /// Span of the name inside the header.
    pub name_span: VirtualSpan,
}

/// The supertypes a `CLASS` or `INTERFACE` header declared.
///
/// Recorded verbatim and **unresolved**: whether any of these names corresponds
/// to a class the workspace declares is the resolve pass's question, and
/// answering it at declare time would make the declare pass depend on the index
/// (which the indexer itself runs, so it would recurse).
///
/// An `INTERFACE` may extend several interfaces, which does not fit
/// `inherits: Option<_>`; its supertype list is recorded in
/// [`implements`](Self::implements) instead. That mirrors
/// `oxabl_index`'s own projection of an interface header, so the two spellings
/// of "the other supertypes, as a set" agree and a consumer's walk needs no
/// special case.
#[derive(Debug, Clone, Default)]
pub struct Supertypes {
    /// The `INHERITS` name, if any. `None` means the header named no parent —
    /// deliberately distinguishable from a parent that failed to resolve, which
    /// is recorded here and simply never links to anything.
    pub inherits: Option<SupertypeRef>,
    /// The `IMPLEMENTS` names, in declaration order (or, for an interface, the
    /// interfaces it extends).
    pub implements: Vec<SupertypeRef>,
}

/// What the index answered when the resolve pass asked about one class name.
///
/// Recorded per name actually asked about — every class this file names (a
/// supertype, a `NEW` or `CAST` operand, a declared type, a static receiver) and
/// every ancestor the chain walk reaches through them — so the *outcome* of a
/// cross-file class lookup survives the pass that made it. A `USING` import
/// alone records nothing: it names no use.
/// Nothing else in the model carries it: a supertype that resolved mints no
/// symbol (the members it contributes do), so without this record a parent no
/// file declares is indistinguishable from one that resolved and contributed
/// nothing.
///
/// A name in a namespace the AVM ships (`Progress.*`, `OpenEdge.*`, ...) that
/// the index does not supply gets no record: no workspace file could supply it,
/// so "absent" would be a claim about the workspace nobody can make. A bare name
/// the implicit `USING Progress.Lang.*` supplies is the same.
///
/// Spellings that differ only in case are one class and share one entry; see
/// [`SymbolTable::record_class_lookup`] for how their answers merge.
///
/// Bookkeeping only. No pass branches on it and no rule may read it — it exists
/// so the analyze envelope can report which files a run consulted and which
/// lookups came back empty, which is the evidence a dependency-extraction
/// consumer needs and the only way the absent-parent case is observable.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ClassLookup {
    /// The index found it, in this file.
    Linked(IndexedFileId),
    /// Searched on the configured paths and genuinely absent.
    Absent,
    /// A file that would declare it was located, and could not be read or
    /// parsed. Separate from [`Self::Absent`] because the envelope's dependency
    /// section is where a user goes to find out *why* a member did not resolve,
    /// and "the file is right there and oxabl could not read it" is a different
    /// answer from "no file declares it" — the first is a gap in oxabl, the
    /// second a fact about the workspace.
    Unusable,
    /// The index declined to choose between candidates.
    Unknowable,
}

/// What the index answered for the spellings of one folded class name, merged.
///
/// The index probes a case-sensitive path per spelling, so `pkg.Base` and
/// `pkg.base` can get different answers, and the record is keyed by the folded
/// name. Merging keeps the result independent of statement order: every file a
/// spelling linked to stays, and a miss never displaces a link. Among misses the
/// one that says most wins: [`ClassLookup::Unusable`], then
/// [`ClassLookup::Unknowable`], then [`ClassLookup::Absent`].
///
/// A miss next to a link is dropped on purpose. The class resolved, so the
/// dependency is the link; the other spelling is a case mismatch the file system
/// is strict about, not a second unresolved class.
#[derive(Debug, Clone, Default)]
struct ClassAnswers {
    links: SmallVec<[IndexedFileId; 1]>,
    miss: Option<ClassLookup>,
}

impl ClassAnswers {
    fn record(&mut self, lookup: ClassLookup) {
        match lookup {
            ClassLookup::Linked(file) => {
                self.miss = None;
                if !self.links.contains(&file) {
                    self.links.push(file);
                }
            }
            // A miss next to a link is dropped; among misses the most
            // informative stays.
            miss => {
                let outranks = self
                    .miss
                    .is_none_or(|kept| miss_rank(miss) > miss_rank(kept));
                if self.links.is_empty() && outranks {
                    self.miss = Some(miss);
                }
            }
        }
    }

    fn iter(&self) -> impl Iterator<Item = ClassLookup> + '_ {
        self.links
            .iter()
            .map(|file| ClassLookup::Linked(*file))
            .chain(self.miss)
    }

    /// One verdict for the name: the link with the lowest file id, so the pick
    /// does not depend on the order the spellings were met in.
    fn first(&self) -> Option<ClassLookup> {
        self.links
            .iter()
            .min_by_key(|file| file.raw())
            .map(|file| ClassLookup::Linked(*file))
            .or(self.miss)
    }
}

fn miss_rank(lookup: ClassLookup) -> u8 {
    match lookup {
        ClassLookup::Unusable => 2,
        ClassLookup::Unknowable => 1,
        ClassLookup::Absent | ClassLookup::Linked(_) => 0,
    }
}

/// A literal or computed `RUN` target the index did not link to a usable file.
///
/// A linked target mints a program symbol (see [`SymbolTable::program_file`]);
/// every other outcome mints nothing, so without this record a `RUN` that missed,
/// was ambiguous, or could not be named at all looks exactly like no `RUN`.
///
/// Bookkeeping only, like [`ClassLookup`]: it exists so a dependency consumer can
/// tell silence from a gap.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnlinkedRun {
    /// The folded target, or the empty atom for `RUN VALUE(...)`, which has none.
    pub name: OxablAtom,
    /// Why the target did not link.
    pub reason: UnresolvedReason,
    /// The file the target maps onto when the index located one it could not use.
    /// A program oxabl cannot parse is still a file the `RUN` depends on.
    pub located: Option<IndexedFileId>,
    /// Where the target is written, in expanded coordinates.
    pub span: VirtualSpan,
}

/// A declared name. Identity is the `SymbolId` issued by [`SymbolTable`];
/// two declarations of the same name in overlapping scopes are distinct
/// symbols.
#[derive(Debug, Clone)]
pub struct Symbol {
    /// Case-folded atom for namespace lookup.
    pub name: OxablAtom,
    pub namespace: NamespaceId,
    pub kind: SymbolKind,
    /// The scope this symbol was declared in. A symbol reachable in
    /// descendant scopes through normal chain-walking never gets cloned;
    /// `SHARED` re-introductions live in `SymbolTable::rebinding_scopes`.
    pub declared_in: ScopeId,
    /// The AST node that introduced this symbol.
    pub declaration: NodeId,
    /// Source span of the declarer's identifier (for diagnostics that
    /// point at the `name`, not the full statement).
    pub name_span: VirtualSpan,
    /// Resolved declared type. Populated by the declare pass for constructs
    /// that carry a type (variables, parameters, properties, fields,
    /// function return types); left `None` for symbols that don't
    /// (procedures, events without a data type, etc.).
    pub data_type: Option<ResolvedType>,
    /// Incremented by the resolve pass on every resolving read reference.
    pub read_count: u32,
    /// Incremented by the resolve pass on every resolving write reference.
    pub write_count: u32,
    pub flags: SymbolFlags,
    /// Link to the backing schema table for `Buffer` / `TempTable` symbols.
    /// Populated at declare time for `DEFINE BUFFER ... FOR <table>` and
    /// `FOR EACH <table>` (and synthesized default-buffer symbols at resolve
    /// time). Valid only under the `Schema` whose `revision()` equals the
    /// owning `Semantic`'s `schema_revision` — never resolve this id against
    /// a `Schema` from a different revision.
    pub table_id: Option<oxabl_schema::TableId>,
}

// Lock the size of a symbol deliberately: a file has one for each declaration.
// Gated to 64-bit; bump the bound deliberately.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Symbol>() <= 64);

impl Symbol {
    /// A symbol the resolve pass synthesizes for something **this file does not
    /// declare** — a schema table's field or default buffer, a workspace class,
    /// an external program, an inherited member.
    ///
    /// The constant fields are the convention, and having one constructor is
    /// what makes it structural rather than restated at each site:
    ///
    /// - `declaration: NodeId::DUMMY` — there is no declaring node in this file,
    ///   so nothing may look one up.
    /// - `name_span` is the **use site**, not a declaration, so a diagnostic can
    ///   still point somewhere real in the file under analysis.
    /// - `declared_in: ScopeId::ROOT` and, load-bearing, the symbol table
    ///   **only** — a synthesized symbol is never inserted into the scope tree.
    ///   That is what stops ordinary name resolution from stumbling onto it; it
    ///   is reachable only through the `references` entry the caller records.
    /// - `read_count` / `write_count` start at zero and are credited by the
    ///   resolve pass exactly as a declared symbol's are.
    ///
    /// `data_type`, `flags`, and `table_id` default to empty/absent; a caller
    /// that carries one fills it in with struct-update syntax.
    pub fn synthesized(
        name: OxablAtom,
        namespace: NamespaceId,
        kind: SymbolKind,
        name_span: VirtualSpan,
    ) -> Self {
        Symbol {
            name,
            namespace,
            kind,
            declared_in: ScopeId::ROOT,
            declaration: NodeId::DUMMY,
            name_span,
            data_type: None,
            read_count: 0,
            write_count: 0,
            flags: SymbolFlags::empty(),
            table_id: None,
        }
    }
}

/// Arena of symbols plus the SHARED rebinding side map.
#[derive(Debug, Default)]
pub struct SymbolTable {
    arena: Vec<Symbol>,
    /// A single `SHARED` variable may be reintroduced in additional scopes
    /// through `NEW SHARED` / `NEW GLOBAL SHARED`. Rather than duplicating
    /// the symbol, we track the rebinding scopes here — mirrors Ruff's
    /// `rebinding_scopes` side map for Python `global`/`nonlocal`.
    pub rebinding_scopes: FxHashMap<SymbolId, Vec<ScopeId>>,
    /// The original block scope of each `DEFINE VARIABLE` the declare pass
    /// hoisted out of a `DO`/`FOR`/`REPEAT`/`CATCH`/`FINALLY` block to its
    /// routine scope (see variable hoisting). Kept as a side map rather than a
    /// `Symbol` field so the common case (no hoisting) neither grows every
    /// symbol nor allocates. The `block-var-used-outside` analysis (LINT0005)
    /// uses it to classify a reference as inside/outside the defining block.
    block_defined: FxHashMap<SymbolId, ScopeId>,
    /// The four **class-and-cross-file** side maps, behind one `Option<Box<…>>`
    /// so a table that needs none of them costs one word rather than four empty
    /// hash maps.
    ///
    /// Same lesson as the maps themselves, one level up. Inline, they grew
    /// `SymbolTable` from 88 to 216 bytes; a `SymbolTable` is built once per
    /// analysis, and on a small file per-run setup *is* the measurement (the
    /// sibling `ResolveWalker::cross_file` note records a ~10% `tiny/resolve`
    /// regression from exactly this shape). The overwhelmingly common file
    /// declares no class and is analyzed with no index attached, so it should
    /// carry none of this.
    ///
    /// Created on the first write. Every reader treats `None` as "no entry",
    /// which is the same answer an empty map gives, so no consumer can tell the
    /// difference.
    side: Option<Box<SymbolSideMaps>>,
    /// A resolve pass counted the reads and the writes of these symbols: the next pass over the
    /// table starts them at zero.
    counted: bool,
    /// The `USING` imports of the analysed file, when it has any and an index
    /// was attached: the names its class header and its members are written
    /// under. A plain field, so that recording them allocates nothing.
    imports: Option<Arc<ImportContext>>,
    /// How temp-tables, and buffers for them, reach their fields. Boxed and
    /// created on first write, like [`Self::side`], so a file with no
    /// temp-table pays one word.
    records: Option<Box<RecordLinks>>,
    /// Whether the declare pass saw at least one declaration with an explicit
    /// `DataType::Class(_)`. When `false`, the resolve pass skips its full-AST
    /// class-type upgrade walk.
    has_class_typed_decl: bool,
}

/// The record a buffer reads from: a schema table, or a temp-table this file
/// declares (identified by its `TempTable` symbol).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum RecordSource {
    Schema(oxabl_schema::TableId),
    TempTable(SymbolId),
}

/// Declare-pass facts about temp-table records. `Symbol::table_id` covers a
/// schema-backed buffer; these cover everything a temp-table needs.
#[derive(Debug, Default)]
struct RecordLinks {
    /// A `Buffer` symbol → the `TempTable` symbol it is a buffer for.
    buffer_for: FxHashMap<SymbolId, SymbolId>,
    /// A `TempTable` symbol → the scope holding its `FIELD` symbols.
    fields: FxHashMap<SymbolId, ScopeId>,
    /// A `TempTable` symbol → the record its `LIKE` clause copies.
    like: FxHashMap<SymbolId, RecordSource>,
    /// The temp-tables and buffers whose `LIKE` or `FOR` names a record the
    /// declare pass could not resolve.
    unlinked: FxHashSet<SymbolId>,
}

/// The built-in types and member rows that a file uses: what the resolve pass minted a symbol
/// for, each list sorted by id.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct BuiltinUses {
    pub types: Vec<BuiltinTypeId>,
    pub members: Vec<BuiltinMemberId>,
}

/// The overload sets and the built-in candidates of the inherited members that the resolve pass
/// minted. The data of all of them is in a few shared vectors, so a member that has many
/// candidates (`JsonObject:Add` has 17) costs a few pushes and no allocation of its own, and no
/// symbol has an entry in a hash table for it.
#[derive(Debug, Default)]
struct InheritedSets {
    /// The overload set of each inherited member with more than one candidate: its anchor, and
    /// where its symbols are in `ids`. Sorted by anchor: symbols are minted in the order of
    /// their ids.
    sets: Vec<SetRecord>,
    /// The symbols of all the sets, one run for each.
    ids: Vec<SymbolId>,
    /// The ranges of symbols that stand for built-in rows, sorted by their first symbol.
    runs: Vec<Run>,
    /// The row that each symbol of a run stands for, in the order of the runs' symbols.
    rows: Vec<BuiltinMemberId>,
    /// For each row of `rows`, where its parameter list is in `params`, or `NO_LIST`.
    spans: Vec<(u32, u32)>,
    /// The parameter lists of the built-in methods, one after the other.
    params: Vec<CallParam>,
}

/// An overload set in [`InheritedSets::ids`].
#[derive(Debug, Clone, Copy)]
struct SetRecord {
    anchor: u32,
    at: u32,
    len: u32,
}

/// A range of consecutive symbols that stand for built-in rows: the symbol `first + n` stands
/// for `rows[at + n]`.
#[derive(Debug, Clone, Copy)]
struct Run {
    first: u32,
    at: u32,
    len: u32,
}

/// The built-in types that the table of [`SymbolSideMaps::builtin_types`] holds before it grows.
const BUILTIN_TYPES_UP_FRONT: usize = 8;

/// A place in a shared vector of [`InheritedSets`]. A file has far fewer than `u32::MAX`
/// symbols, so the place saturates only on a table that cannot exist.
fn position(len: usize) -> u32 {
    u32::try_from(len).unwrap_or(u32::MAX)
}

/// The `spans` entry of a row that has no parameter list (a property or an event).
const NO_LIST: (u32, u32) = (u32::MAX, u32::MAX);

impl InheritedSets {
    /// The place in `rows` of the row that `sym` stands for.
    fn place_of(&self, sym: SymbolId) -> Option<usize> {
        let at = self.runs.partition_point(|run| run.first <= sym.raw());
        let run = self.runs.get(at.checked_sub(1)?)?;
        let offset = sym.raw() - run.first;
        (offset < run.len).then(|| (run.at + offset) as usize)
    }

    /// The parameter list of the built-in method that `sym` stands for.
    #[inline(never)]
    fn list_of(&self, sym: SymbolId) -> Option<&[CallParam]> {
        let (start, end) = *self.spans.get(self.place_of(sym)?)?;
        self.params.get(start as usize..end as usize)
    }

    /// The symbols of the overload set whose anchor is `anchor`.
    #[inline(never)]
    fn overloads(&self, anchor: SymbolId) -> Option<&[SymbolId]> {
        let place = self
            .sets
            .binary_search_by_key(&anchor.raw(), |set| set.anchor)
            .ok()?;
        let set = self.sets[place];
        self.ids.get(set.at as usize..(set.at + set.len) as usize)
    }

    /// Keep that `sym` stands for `row`. The parameter list of a method follows, one
    /// [`Self::params`] push for each parameter, and ends with [`Self::end_method`].
    fn begin_candidate(&mut self, sym: SymbolId, row: BuiltinMemberId) {
        // The first set of a file takes room for a few more, so the vectors grow once.
        if self.rows.capacity() == 0 {
            self.rows.reserve(32);
            self.spans.reserve(32);
            self.params.reserve(64);
            self.ids.reserve(32);
            self.runs.reserve(8);
            self.sets.reserve(8);
        }
        let place = position(self.rows.len());
        let new_run = Run {
            first: sym.raw(),
            at: place,
            len: 1,
        };
        match self.runs.last_mut() {
            Some(run) if run.first + run.len == sym.raw() && run.at + run.len == place => {
                run.len += 1;
            }
            // Symbols are minted in id order, so a run starts after the last one.
            Some(run) if run.first + run.len > sym.raw() => {
                // A caller that records its rows in another order.
                let at = self
                    .runs
                    .partition_point(|other| other.first < new_run.first);
                self.runs.insert(at, new_run);
            }
            _ => self.runs.push(new_run),
        }
        self.rows.push(row);
        self.spans.push(NO_LIST);
    }

    /// Start the parameter list of the candidate that [`Self::begin_candidate`] added.
    fn begin_method(&mut self) {
        let start = position(self.params.len());
        if let Some(span) = self.spans.last_mut() {
            *span = (start, start);
        }
    }

    /// End the parameter list of the candidate that [`Self::begin_candidate`] added.
    fn end_method(&mut self) {
        let end = position(self.params.len());
        if let Some(span) = self.spans.last_mut() {
            span.1 = end;
        }
    }
}

/// The `SymbolTable` side maps only a class-bearing file or an index-backed run
/// populates. Reached exclusively through `SymbolTable`'s accessors, which is
/// what lets the box be created lazily without any caller knowing.
#[derive(Debug, Default)]
struct SymbolSideMaps {
    /// Canonical parameter signatures for locally declared methods.
    method_signatures: FxHashMap<SymbolId, Vec<String>>,
    /// All declarations sharing an overloaded method name, keyed by the
    /// symbol retained in the scope binding map.
    method_overloads: FxHashMap<SymbolId, Vec<SymbolId>>,
    /// The supertypes each `Class` / `Interface` symbol's header named, recorded
    /// by the declare pass and consumed by the resolve pass's chain walk.
    ///
    /// A **typed record** rather than a [`SymbolFlags`] bit — there is no yes/no
    /// fact here to flag, the payload is names and spans — but a side map rather
    /// than a `Symbol` field, for the reason `block_defined` above gives and
    /// because that reason turned out to be measurable: even boxed to one
    /// pointer, the field grew `Symbol` from 64 to 72 bytes and cost the declare
    /// pass 17–25% across every benchmark fixture. Classes are a small minority
    /// of symbols and nothing on the hot path reads this, so the map is entirely
    /// absent from the common file.
    supertypes: FxHashMap<SymbolId, Supertypes>,
    /// Supertype identities resolved by the resolve pass. The authored names
    /// above remain for diagnostics; assignability consumes these edges.
    resolved_supertypes: FxHashMap<SymbolId, Vec<SymbolId>>,
    /// The parameter list of each method declaration with a known list, as
    /// the declare pass reads it. Absent means "not known".
    method_param_decls: FxHashMap<SymbolId, Arc<[MemberParam]>>,
    /// The same lists with their class names resolved in this file, for local
    /// methods and for the candidates of a workspace method.
    method_params: FxHashMap<SymbolId, Arc<[CallParam]>>,
    /// For a method of a class of the analysed file, the declarations of its
    /// name that the class inherits, apart from its own overload set.
    inherited_candidates: FxHashMap<SymbolId, Vec<SymbolId>>,
    /// Member references (`obj:Name`, `obj:Call()`, a method call inside its
    /// class) that resolved but whose type oxabl does not know: the member is
    /// static through an instance or the reverse, the class is on an
    /// inheritance cycle, or the method's candidates may be incomplete.
    untyped_members: FxHashSet<NodeId>,
    /// The class an expression evaluates to when no symbol carries it:
    /// `THIS-OBJECT` in a class body and `CAST(x, Cls)`.
    expr_classes: FxHashMap<NodeId, SymbolId>,
    /// Classes whose header names a workspace supertype that did not resolve.
    /// The class lattice cannot say what such a class widens to past that point.
    incomplete_chains: FxHashSet<SymbolId>,
    /// The indexed file that supplies each synthesized external-program symbol —
    /// the file a literal `RUN` target resolved to.
    ///
    /// A side map for the reason [`Self::supertypes`] documents: eight more bytes
    /// on `Symbol` cost the declare pass 17–25%, and resolved `RUN` targets are a
    /// handful per file at most. Absent entirely
    /// from a run with no index attached, which is what keeps a single-file
    /// analysis at exactly its current cost.
    program_files: FxHashMap<SymbolId, IndexedFileId>,
    /// For each `DEFINE SHARED` consumer symbol, the indexed file whose
    /// `DEFINE NEW [GLOBAL] SHARED` definition it corresponds to.
    ///
    /// **This is the whole link.** It records *which file*, and nothing else: the
    /// consumer's own declaration remains the type of record, and no diagnostic
    /// compares the two declarations. Retyping from the producer, or reporting a
    /// disagreement between them, is deferred follow-up work — doing either here
    /// would produce new findings from a pass whose contract is that it produces
    /// none.
    ///
    /// Deliberately separate from [`Self::program_files`] even though both map a
    /// symbol to a file. They are different facts: a program symbol *is* defined
    /// in the file it names, while a `SHARED` consumer is defined right here and
    /// merely has a counterpart elsewhere. One map would force a consumer to
    /// re-derive which of the two it was looking at.
    shared_producers: FxHashMap<SymbolId, IndexedFileId>,
    /// Every class name the resolve pass asked the index about, and what came
    /// back. Keyed by the **folded** class name, since that is the index's own
    /// identity for a name: two spellings of one class share one entry, and their
    /// answers merge (see [`ClassAnswers`]) rather than the later one winning.
    ///
    /// Keyed by name rather than by [`SymbolId`] because most of these names have
    /// no symbol in this table: a resolved supertype contributes members, not a
    /// symbol of its own, and an absent one contributes nothing at all. That is
    /// exactly why the map is needed — see [`ClassLookup`].
    ///
    /// A side map for the reason [`Self::supertypes`] documents, and absent
    /// entirely from a run with no index attached or one whose classes nobody
    /// inherits from.
    class_lookups: FxHashMap<OxablAtom, ClassAnswers>,
    /// The file a class lookup located but could not use, keyed like
    /// [`Self::class_lookups`]. Separate from [`ClassLookup::Unusable`] so that
    /// enum stays a plain verdict.
    unusable_class_files: FxHashMap<OxablAtom, IndexedFileId>,
    /// Every `RUN` target that did not link, in walk order.
    unlinked_runs: Vec<UnlinkedRun>,
    /// Every place this file names a class whose lookup is in
    /// [`Self::class_lookups`], keyed the same way, in walk order.
    ///
    /// One row per mention rather than one per name. The semantic layer works in
    /// expanded coordinates and cannot tell a mention in the file's own bytes from
    /// one spliced in from an include, so it keeps them all and lets the edge
    /// builder, which holds the expansion's mapping, pick a site of each kind.
    class_sites: Vec<(OxablAtom, VirtualSpan)>,
    /// Where an unmodelled statement (`PUT`, `EXPORT`, ...) names something that
    /// may be a class — `NEW x(...)` or a `name:` member access — and the walk
    /// could neither attribute it to a class nor rule it out.
    unattributed_unmodelled_uses: Vec<VirtualSpan>,
    /// The statements of the `CONSTRUCTOR STATIC` declarations. A constructor
    /// has no symbol, so the flag of a routine has no place on one.
    static_constructors: Vec<NodeId>,
    /// The name each synthesized class symbol was asked of the index under,
    /// with the spelling the source used, which a file path derives from.
    indexed_class_names: FxHashMap<SymbolId, IndexName>,
    /// What each symbol that stands for, or is declared with, a documented built-in class
    /// means in [`Catalog::shipped`](crate::builtin::Catalog::shipped).
    builtin: FxHashMap<SymbolId, BuiltinTypeId>,
    /// The symbol of each built-in type that the file uses: the reverse of the type symbols of
    /// `builtin`. A supertype that the file does not name gets none: the class lattice reads the
    /// ancestors of the catalog.
    builtin_types: FxHashMap<BuiltinTypeId, SymbolId>,
    /// The overload sets and the built-in member rows of the inherited members.
    inherited_sets: InheritedSets,
    /// The built-in types and member rows that the file uses.
    builtin_uses: BuiltinUses,
    /// What the resolve pass found out about .NET types of the catalog: the
    /// declarations, expressions and members that name one.
    dotnet: crate::dotnet::DotnetFacts,
    /// The navigation record, kept only when the context asks for it
    /// ([`AnalysisContext::record_sites`](crate::AnalysisContext::record_sites)).
    navigation: Navigation,
    /// Declared class type names (`AS <name>`, `VAR <name>`, `RETURNS <name>`,
    /// `METHOD ... <name>`, `CATCH ... AS <name>`, generic type arguments) that
    /// resolved to no class. Empty on clean files.
    unresolved_types: Vec<UnresolvedTypeRef>,
}

/// A class type name in a declaration that resolved to no class.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnresolvedTypeRef {
    /// The class name as written in the source.
    pub name: String,
    /// Byte span of the type name in the expanded text.
    pub span: oxabl_ast::Span,
    /// Why the name did not resolve.
    pub reason: crate::UnresolvedReason,
}

/// Where the file names something, and the files behind synthesized symbols.
/// Read by editor navigation (go to definition, document links).
#[derive(Debug, Default)]
struct Navigation {
    sites: Vec<Site>,
    class_files: FxHashMap<SymbolId, IndexedFileId>,
    member_files: FxHashMap<SymbolId, IndexedFileId>,
    field_tables: FxHashMap<SymbolId, oxabl_schema::TableId>,
    like_field_owners: FxHashMap<VirtualSpan, SymbolId>,
    unmodelled: Vec<VirtualSpan>,
    /// Calls resolved as built-in functions in a class with an ancestor whose
    /// members were not read, which may declare a method of that name.
    maybe_member_calls: FxHashSet<NodeId>,
}

/// One place the analysed text names something, in expanded coordinates.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Site {
    pub span: VirtualSpan,
    pub target: SiteTarget,
    /// Whether the statement changes the value the name stands for: an
    /// assignment target, an `OUTPUT` or `INPUT-OUTPUT` argument, a record
    /// the statement creates, changes or deletes.
    pub write: bool,
}

/// What a [`Site`] names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SiteTarget {
    /// A reference; its answer is the entry for this node in
    /// [`Semantic::references`](crate::Semantic::references), if any.
    Reference(NodeId),
    /// A literal `RUN` target, answered like [`Self::Reference`].
    Run(NodeId),
    /// A `USING` name, answered like [`Self::Reference`]. A wildcard has no
    /// answer.
    Using(NodeId),
    /// A class name in a type position, and what it resolved to.
    Type(crate::Resolution),
    /// A name in a statement position that resolved to this symbol.
    Symbol(SymbolId),
    /// A schema table named where no buffer is meant (`DEFINE BUFFER b FOR t`).
    Table(oxabl_schema::TableId),
    /// A field of this schema table, named as the site's text, reached through a
    /// temp-table's `LIKE`.
    SchemaField(oxabl_schema::TableId),
}

impl SymbolTable {
    pub fn new() -> Self {
        SymbolTable::default()
    }

    /// Start the read and write counts at zero when a resolve pass counted them before: the
    /// counts of a pass are the counts of its references alone. A table that no pass counted
    /// has every count at zero, and costs one test.
    pub(crate) fn reset_counts(&mut self) {
        if !self.counted {
            return;
        }
        for symbol in &mut self.arena {
            symbol.read_count = 0;
            symbol.write_count = 0;
        }
        self.counted = false;
    }

    /// Note that a resolve pass counted the reads and writes of the table.
    pub(crate) fn mark_counted(&mut self) {
        self.counted = true;
    }

    /// Number of symbols in the arena.
    pub fn len(&self) -> usize {
        self.arena.len()
    }

    pub fn is_empty(&self) -> bool {
        self.arena.is_empty()
    }

    /// Insert a symbol; the returned id is stable within this table.
    pub fn insert(&mut self, symbol: Symbol) -> SymbolId {
        let id = SymbolId::new(self.arena.len() as u32);
        self.arena.push(symbol);
        id
    }

    /// Populate the arena with the precomputed built-in handles in one
    /// allocation, avoiding repeated growth during [`crate::builtins::seed`].
    pub(crate) fn seed_builtins(&mut self, builtins: &[Symbol]) {
        debug_assert!(
            self.arena.is_empty(),
            "seed_builtins requires an empty table"
        );
        // Round up to a power of two (64 for 49 handles) so small files do not
        // reallocate immediately on their first user declaration.
        self.arena.reserve(builtins.len().next_power_of_two());
        self.arena.extend_from_slice(builtins);
    }

    pub fn get(&self, id: SymbolId) -> &Symbol {
        &self.arena[id.raw() as usize]
    }

    pub fn get_mut(&mut self, id: SymbolId) -> &mut Symbol {
        &mut self.arena[id.raw() as usize]
    }

    pub fn iter(&self) -> impl Iterator<Item = (SymbolId, &Symbol)> {
        self.arena
            .iter()
            .enumerate()
            .map(|(i, s)| (SymbolId::new(i as u32), s))
    }

    /// Record that `sym` has been reintroduced in `scope` via
    /// `SHARED`/`NEW SHARED`/`NEW GLOBAL SHARED`.
    pub fn record_rebinding(&mut self, sym: SymbolId, scope: ScopeId) {
        self.rebinding_scopes.entry(sym).or_default().push(scope);
    }

    /// The side maps, created on first write. Private: the box is an allocation
    /// detail, and every reader goes through an accessor that treats an absent
    /// box as an absent entry.
    fn side_mut(&mut self) -> &mut SymbolSideMaps {
        self.side.get_or_insert_with(Default::default)
    }

    /// Record the supertypes `sym`'s class or interface header named.
    ///
    /// Only called for a header that named at least one, so a class with no
    /// parent has no entry — which is what makes "declares no parent"
    /// distinguishable from "declares one that resolved to nothing".
    pub fn record_supertypes(&mut self, sym: SymbolId, supertypes: Supertypes) {
        self.side_mut().supertypes.insert(sym, supertypes);
    }

    /// The supertypes `sym`'s header named, or `None` when it named none (or
    /// `sym` is not a class or interface at all).
    pub fn supertypes(&self, sym: SymbolId) -> Option<&Supertypes> {
        self.side.as_deref()?.supertypes.get(&sym)
    }

    pub fn record_resolved_supertypes(&mut self, sym: SymbolId, parents: Vec<SymbolId>) {
        if !parents.is_empty() {
            self.side_mut().resolved_supertypes.insert(sym, parents);
        }
    }

    /// Whether any class or interface of the file has a resolved supertype.
    pub(crate) fn has_resolved_supertypes(&self) -> bool {
        self.side
            .as_deref()
            .is_some_and(|side| !side.resolved_supertypes.is_empty())
    }

    pub fn resolved_supertypes(&self, sym: SymbolId) -> &[SymbolId] {
        self.side
            .as_deref()
            .and_then(|side| side.resolved_supertypes.get(&sym))
            .map_or(&[], Vec::as_slice)
    }

    pub(crate) fn record_method_param_decls(&mut self, sym: SymbolId, params: Arc<[MemberParam]>) {
        self.side_mut().method_param_decls.insert(sym, params);
    }

    /// The parameter list the declaration of method `sym` shows, or `None`
    /// when it is not known.
    pub fn method_param_decls(&self, sym: SymbolId) -> Option<&Arc<[MemberParam]>> {
        self.side.as_deref()?.method_param_decls.get(&sym)
    }

    /// Every method declaration with a known parameter list, in id order.
    pub(crate) fn methods_with_param_decls(&self) -> Vec<(SymbolId, Arc<[MemberParam]>)> {
        let Some(side) = self.side.as_deref() else {
            return Vec::new();
        };
        let mut out: Vec<_> = side
            .method_param_decls
            .iter()
            .map(|(id, p)| (*id, Arc::clone(p)))
            .collect();
        out.sort_unstable_by_key(|(id, _)| id.raw());
        out
    }

    pub(crate) fn record_method_params(&mut self, sym: SymbolId, params: Arc<[CallParam]>) {
        self.side_mut().method_params.insert(sym, params);
    }

    /// The parameter list of method `sym` with its class names resolved, or
    /// `None` when it is not known.
    pub fn method_params(&self, sym: SymbolId) -> Option<&[CallParam]> {
        let side = self.side.as_deref()?;
        // The built-in candidates first: the overload pick reads one list for each of them. A
        // file with no built-in member has no list to read there, and a symbol is a built-in
        // candidate or a declaration, never both.
        if !side.inherited_sets.rows.is_empty()
            && let Some(params) = side.inherited_sets.list_of(sym)
        {
            return Some(params);
        }
        side.method_params.get(&sym).map(|params| &**params)
    }

    pub(crate) fn record_inherited_candidates(&mut self, anchor: SymbolId, members: Vec<SymbolId>) {
        if !members.is_empty() {
            self.side_mut().inherited_candidates.insert(anchor, members);
        }
    }

    /// The inherited declarations of the name of the local method `anchor`,
    /// which the overload pick reads with its own overload set.
    pub fn inherited_candidates(&self, anchor: SymbolId) -> &[SymbolId] {
        self.side
            .as_deref()
            .and_then(|side| side.inherited_candidates.get(&anchor))
            .map_or(&[], Vec::as_slice)
    }

    pub(crate) fn has_inherited_candidates(&self, anchor: SymbolId) -> bool {
        self.side
            .as_deref()
            .is_some_and(|side| side.inherited_candidates.contains_key(&anchor))
    }

    pub(crate) fn mark_untyped_member(&mut self, node: NodeId) {
        self.side_mut().untyped_members.insert(node);
    }

    /// Whether the member reference at `node` resolved with a type oxabl does
    /// not know.
    pub fn is_untyped_member(&self, node: NodeId) -> bool {
        self.side
            .as_deref()
            .is_some_and(|side| side.untyped_members.contains(&node))
    }

    pub(crate) fn record_expr_class(&mut self, node: NodeId, class: SymbolId) {
        self.side_mut().expr_classes.insert(node, class);
    }

    /// The class the expression at `node` evaluates to, when only the
    /// expression carries it (`THIS-OBJECT`, `CAST`).
    pub fn expr_class(&self, node: NodeId) -> Option<SymbolId> {
        self.side.as_deref()?.expr_classes.get(&node).copied()
    }

    /// Whether `sym` is a class method: a local `METHOD` or an inherited one.
    pub fn is_method(&self, sym: SymbolId) -> bool {
        let symbol = self.get(sym);
        symbol.kind == SymbolKind::Function
            && (self.method_signature(sym).is_some()
                || symbol.flags.contains(SymbolFlags::INHERITED))
    }

    /// Record that `sym`'s header names a supertype that did not resolve, so
    /// its inheritance chain is not known past that class.
    pub(crate) fn record_incomplete_chain(&mut self, sym: SymbolId) {
        self.side_mut().incomplete_chains.insert(sym);
    }

    /// Whether `sym`'s header names a supertype that did not resolve.
    pub fn has_incomplete_chain(&self, sym: SymbolId) -> bool {
        self.side
            .as_deref()
            .is_some_and(|side| side.incomplete_chains.contains(&sym))
    }

    pub(crate) fn record_method_signature(&mut self, sym: SymbolId, signature: Vec<String>) {
        self.side_mut().method_signatures.insert(sym, signature);
    }

    pub(crate) fn method_signature(&self, sym: SymbolId) -> Option<&[String]> {
        self.side
            .as_deref()?
            .method_signatures
            .get(&sym)
            .map(Vec::as_slice)
    }

    pub(crate) fn record_method_overload(&mut self, anchor: SymbolId, member: SymbolId) {
        let members = self
            .side_mut()
            .method_overloads
            .entry(anchor)
            .or_insert_with(|| vec![anchor]);
        members.push(member);
    }

    /// Keep the overload set of an inherited member: its symbols, the first of which is the
    /// anchor. One record for the set, with no allocation of its own.
    pub(crate) fn record_inherited_set(&mut self, members: &[SymbolId]) {
        debug_assert!(members.len() > 1, "a set of one is no overload set");
        let sets = &mut self.side_mut().inherited_sets;
        let at = position(sets.ids.len());
        sets.ids.extend_from_slice(members);
        let record = SetRecord {
            anchor: members[0].raw(),
            at,
            len: position(members.len()),
        };
        // Symbols are minted in id order, so a set is almost always the last one.
        let place = sets.sets.partition_point(|set| set.anchor < record.anchor);
        sets.sets.insert(place, record);
    }

    #[inline]
    pub fn method_overloads(&self, anchor: SymbolId) -> Option<&[SymbolId]> {
        let side = self.side.as_deref()?;
        if let Some(members) = side.method_overloads.get(&anchor) {
            return Some(members);
        }
        // A file with no inherited overload set has none to read.
        if side.inherited_sets.sets.is_empty() {
            return None;
        }
        side.inherited_sets.overloads(anchor)
    }

    pub fn is_overloaded_method(&self, anchor: SymbolId) -> bool {
        self.method_overloads(anchor)
            .is_some_and(|members| members.len() > 1)
    }

    /// The return type an overload set can be judged by, or `None` when `anchor`
    /// names no overload set at all and the caller should read the symbol's own
    /// type as usual.
    ///
    /// Overload *selection* is not modelled — oxabl matches no argument list
    /// against a signature — so a set whose members return **different** types
    /// yields [`ResolvedType::Unknown`], the lattice bottom, leaving the
    /// expression unjudged rather than judged by an arbitrary candidate. A set
    /// whose members all return the **same** type needs no selection: whichever
    /// candidate the AVM picks, the value has that type, so the ordinary
    /// widening ladder still applies. That keeps the common ABL idiom of
    /// overloading on parameters alone judgeable, which an unconditional
    /// `Unknown` silently gave up.
    pub fn overload_set_data_type(&self, anchor: SymbolId) -> Option<ResolvedType> {
        let members = self.method_overloads(anchor)?;
        if members.len() <= 1 {
            return None;
        }
        let mut folded: Option<&ResolvedType> = None;
        for member in members {
            // A member with no declared type is `VOID` or names no type; it
            // cannot agree with a typed sibling, so the set is unknowable.
            let Some(ty) = self.get(*member).data_type.as_ref() else {
                return Some(ResolvedType::Unknown);
            };
            match folded {
                None => folded = Some(ty),
                Some(seen) if seen == ty => {}
                Some(_) => return Some(ResolvedType::Unknown),
            }
        }
        Some(folded.cloned().unwrap_or(ResolvedType::Unknown))
    }

    /// Record that synthesized program symbol `sym` is supplied by indexed file
    /// `file`. Only the resolve pass calls this, and only for a symbol it
    /// synthesized from a resolved literal `RUN` target.
    pub fn record_program_file(&mut self, sym: SymbolId, file: IndexedFileId) {
        self.side_mut().program_files.insert(sym, file);
    }

    /// The indexed file supplying `sym`, or `None` when `sym` is not a
    /// synthesized external-program symbol — which includes every locally
    /// declared `PROCEDURE`, since a local declaration is supplied by this file.
    pub fn program_file(&self, sym: SymbolId) -> Option<IndexedFileId> {
        self.side.as_deref()?.program_files.get(&sym).copied()
    }

    /// Record that `DEFINE SHARED` consumer `sym` corresponds to the
    /// `DEFINE NEW [GLOBAL] SHARED` definition in `file`.
    pub fn record_shared_producer(&mut self, sym: SymbolId, file: IndexedFileId) {
        self.side_mut().shared_producers.insert(sym, file);
    }

    /// The file producing the `SHARED` name `sym` consumes, or `None` when no
    /// producer was located.
    ///
    /// `None` covers three genuinely different situations on purpose — no index
    /// was attached, no indexed file defines the name, or two do and the index
    /// declined to choose. None of them is a link, and a consumer of this map
    /// wants the link or nothing; the reason a link is absent is the index's
    /// business, not the symbol table's.
    pub fn shared_producer(&self, sym: SymbolId) -> Option<IndexedFileId> {
        self.side.as_deref()?.shared_producers.get(&sym).copied()
    }

    /// Record what the index answered for class name `name`. The resolve pass
    /// calls this from the chain walk and from every site that names a class.
    ///
    /// Answers for one folded name merge instead of overwriting: a link beats a
    /// miss, and several links all stay. The result is the same whatever order the
    /// calls come in.
    pub fn record_class_lookup(&mut self, name: &OxablAtom, lookup: ClassLookup) {
        self.side_mut()
            .class_lookups
            .entry(name.clone())
            .or_default()
            .record(lookup);
    }

    /// What the index answered for folded class name `name`, or `None` when the
    /// pass never asked about it — which is the common case: with no index
    /// attached nothing is asked, and a file that names no class asks nothing
    /// either. A name that linked to several files answers with the one of lowest
    /// id; [`Self::class_lookups`] has all of them.
    pub fn class_lookup(&self, name: &OxablAtom) -> Option<ClassLookup> {
        self.side.as_deref()?.class_lookups.get(name)?.first()
    }

    /// Every class lookup this run made, in **unspecified order** — a hash map's
    /// order, so a consumer that renders these must sort them itself. A name
    /// appears once per distinct answer, which is more than once only when its
    /// spellings linked to different files.
    pub fn class_lookups(&self) -> impl Iterator<Item = (&OxablAtom, ClassLookup)> {
        self.side.as_deref().into_iter().flat_map(|side| {
            side.class_lookups
                .iter()
                .flat_map(|(name, answers)| answers.iter().map(move |lookup| (name, lookup)))
        })
    }

    /// Record the file a class lookup located but could not use. Where two
    /// spellings located different files, the one of lowest id is kept.
    pub fn record_unusable_class_file(&mut self, name: &OxablAtom, file: IndexedFileId) {
        self.side_mut()
            .unusable_class_files
            .entry(name.clone())
            .and_modify(|kept| {
                if file.raw() < kept.raw() {
                    *kept = file;
                }
            })
            .or_insert(file);
    }

    /// The file behind a class lookup that answered [`ClassLookup::Unusable`], or
    /// `None` when the index could not say which file it was.
    pub fn unusable_class_file(&self, name: &OxablAtom) -> Option<IndexedFileId> {
        self.side
            .as_deref()?
            .unusable_class_files
            .get(name)
            .copied()
    }

    /// Record a `RUN` target that did not link.
    pub fn record_unlinked_run(&mut self, run: UnlinkedRun) {
        self.side_mut().unlinked_runs.push(run);
    }

    /// Every `RUN` target that did not link, in walk order.
    pub fn unlinked_runs(&self) -> &[UnlinkedRun] {
        self.side.as_deref().map_or(&[], |side| &side.unlinked_runs)
    }

    /// Record that this file names class `name` at `site`. The name is the key
    /// its lookup was recorded under by [`Self::record_class_lookup`].
    pub fn record_class_site(&mut self, name: &OxablAtom, site: VirtualSpan) {
        self.side_mut().class_sites.push((name.clone(), site));
    }

    /// Every place this file names a class, in walk order, in expanded
    /// coordinates. A name may appear many times; a class reached only through
    /// another class's header (an ancestor found by the chain walk) has no site
    /// here, because this file never writes it.
    pub fn class_sites(&self) -> &[(OxablAtom, VirtualSpan)] {
        self.side
            .as_deref()
            .map_or(&[], |side| side.class_sites.as_slice())
    }

    /// Record that the constructor statement `node` is `CONSTRUCTOR STATIC`.
    pub(crate) fn record_static_constructor(&mut self, node: NodeId) {
        self.side_mut().static_constructors.push(node);
    }

    /// Whether the constructor statement `node` is `CONSTRUCTOR STATIC`.
    pub fn is_static_constructor(&self, node: NodeId) -> bool {
        self.side
            .as_deref()
            .is_some_and(|side| side.static_constructors.contains(&node))
    }

    /// Record a place in an unmodelled statement that may name a class and was
    /// neither attributed to one nor ruled out.
    pub fn record_unattributed_unmodelled_use(&mut self, site: VirtualSpan) {
        self.side_mut().unattributed_unmodelled_uses.push(site);
    }

    /// Whether any unmodelled statement may name a class this table has no record
    /// of. A reference there could have produced a dependency that is absent.
    pub fn has_unattributed_unmodelled_use(&self) -> bool {
        self.side
            .as_deref()
            .is_some_and(|side| !side.unattributed_unmodelled_uses.is_empty())
    }

    /// Every place an unmodelled statement may name a class this table has no
    /// record of, in walk order, in expanded coordinates.
    pub fn unattributed_unmodelled_uses(&self) -> &[VirtualSpan] {
        self.side
            .as_deref()
            .map_or(&[], |side| &side.unattributed_unmodelled_uses)
    }

    /// Record a navigation site. Only the resolve pass calls this, and only when
    /// the context records sites.
    pub(crate) fn record_site(&mut self, site: Site) {
        self.side_mut().navigation.sites.push(site);
    }

    /// Every navigation site, in walk order. Empty unless the analysis context
    /// recorded them.
    pub fn sites(&self) -> &[Site] {
        self.side
            .as_deref()
            .map_or(&[], |side| side.navigation.sites.as_slice())
    }

    pub(crate) fn record_maybe_member_call(&mut self, node: NodeId) {
        self.side_mut().navigation.maybe_member_calls.insert(node);
    }

    /// Whether the built-in call `node` may be a method of an ancestor that was
    /// not read. Kept only when the analysis context recorded sites.
    pub fn may_be_member_call(&self, node: NodeId) -> bool {
        self.side
            .as_deref()
            .is_some_and(|side| side.navigation.maybe_member_calls.contains(&node))
    }

    pub(crate) fn record_imports(&mut self, imports: Arc<ImportContext>) {
        self.imports = Some(imports);
    }

    /// The `USING` imports of the analysed file. `None` when it has none, or
    /// when no index was attached.
    pub fn imports(&self) -> Option<&Arc<ImportContext>> {
        self.imports.as_ref()
    }

    pub(crate) fn record_indexed_class_name(&mut self, sym: SymbolId, name: IndexName) {
        self.side_mut().indexed_class_names.insert(sym, name);
    }

    /// Record that the declaration `sym` names the built-in type `ty` as its type.
    pub(crate) fn record_builtin_type(&mut self, sym: SymbolId, ty: BuiltinTypeId) {
        self.side_mut().builtin.insert(sym, ty);
    }

    /// Record that `sym` is the symbol of the built-in type `ty`: a file has one for each type
    /// that it uses.
    pub(crate) fn record_builtin_type_symbol(&mut self, sym: SymbolId, ty: BuiltinTypeId) {
        let side = self.side_mut();
        side.builtin.insert(sym, ty);
        // A file names a few built-in types: one allocation holds them.
        if side.builtin_types.capacity() == 0 {
            side.builtin_types.reserve(BUILTIN_TYPES_UP_FRONT);
        }
        let earlier = side.builtin_types.insert(ty, sym);
        assert!(earlier.is_none(), "a built-in type has one symbol");
    }

    /// The symbol of the built-in type `ty`, if the file has one: one read of a map.
    pub fn builtin_type_symbol(&self, ty: BuiltinTypeId) -> Option<SymbolId> {
        self.side.as_deref()?.builtin_types.get(&ty).copied()
    }

    /// The documented built-in class that `sym` is, or that its declaration names as its
    /// type. `None` for any other symbol.
    pub fn builtin_type(&self, sym: SymbolId) -> Option<BuiltinTypeId> {
        self.side.as_deref()?.builtin.get(&sym).copied()
    }

    /// Record that `sym` is a member of a built-in type: the row of the catalog that it stands
    /// for.
    pub(crate) fn record_builtin_member(&mut self, sym: SymbolId, row: BuiltinMemberId) {
        self.side_mut().inherited_sets.begin_candidate(sym, row);
    }

    /// [`Self::record_builtin_member`] for a method: the parameters follow, each one with
    /// [`Self::record_builtin_param`], and [`Self::end_builtin_method`] ends the list. The list
    /// is made in place, so no list is allocated for the method.
    pub(crate) fn begin_builtin_method(&mut self, sym: SymbolId, row: BuiltinMemberId) {
        let sets = &mut self.side_mut().inherited_sets;
        sets.begin_candidate(sym, row);
        sets.begin_method();
    }

    /// The next parameter of the method of [`Self::begin_builtin_method`].
    pub(crate) fn record_builtin_param(&mut self, param: CallParam) {
        self.side_mut().inherited_sets.params.push(param);
    }

    /// The end of the parameter list of [`Self::begin_builtin_method`].
    pub(crate) fn end_builtin_method(&mut self) {
        self.side_mut().inherited_sets.end_method();
    }

    /// The row of the catalog that the member symbol `sym` stands for: one row for each
    /// overload. `None` for any other symbol.
    pub fn builtin_member(&self, sym: SymbolId) -> Option<BuiltinMemberId> {
        let sets = &self.side.as_deref()?.inherited_sets;
        sets.rows.get(sets.place_of(sym)?).copied()
    }

    /// Keep the built-in types that the file has a symbol for and, with them, the member rows
    /// of the symbols that stand for a built-in member (the end of the resolve pass).
    pub(crate) fn record_builtin_uses(&mut self) {
        let side = self.side_mut();
        let mut types: Vec<BuiltinTypeId> = side.builtin_types.keys().copied().collect();
        types.sort_unstable();
        let mut members: Vec<BuiltinMemberId> = side.inherited_sets.rows.clone();
        members.sort_unstable();
        members.dedup();
        side.builtin_uses = BuiltinUses { types, members };
    }

    /// The built-in types and member rows that the file uses, each sorted by id: the keys that
    /// the workspace pass keeps for find references of a built-in name.
    pub fn builtin_uses(&self) -> &BuiltinUses {
        static NONE: BuiltinUses = BuiltinUses {
            types: Vec::new(),
            members: Vec::new(),
        };
        self.side
            .as_deref()
            .map_or(&NONE, |side| &side.builtin_uses)
    }

    /// The built-in type that the class or interface symbol `sym` stands for. `None` for a
    /// declaration of that type, and for any other symbol.
    pub fn builtin_class(&self, sym: SymbolId) -> Option<BuiltinTypeId> {
        let ty = self.builtin_type(sym)?;
        matches!(
            self.get(sym).kind,
            SymbolKind::Class | SymbolKind::Interface
        )
        .then_some(ty)
    }

    pub(crate) fn dotnet_facts_mut(&mut self) -> &mut crate::dotnet::DotnetFacts {
        &mut self.side_mut().dotnet
    }

    /// The type of the catalog that the declaration of `sym` names (a variable,
    /// a parameter, a property, or a routine's return type). `None` for any
    /// other declaration, and always `None` with no catalog attached.
    pub fn dotnet_type(&self, sym: SymbolId) -> Option<oxabl_dotnet::DotnetTypeId> {
        self.side.as_deref()?.dotnet.declared(sym)
    }

    /// The type of the catalog that the expression `node` evaluates to or
    /// names: a `NEW`, a type-name receiver, or a member that returns one.
    pub fn dotnet_expr(&self, node: NodeId) -> Option<crate::DotnetExpr> {
        self.side.as_deref()?.dotnet.expr(node)
    }

    /// The member of the catalog that the member access or call `node`
    /// resolved to. With several overloads, the first of the nearest type.
    pub fn dotnet_member(&self, node: NodeId) -> Option<crate::DotnetMemberRef> {
        self.side.as_deref()?.dotnet.member(node)
    }

    /// The qualified name under which the synthesized class symbol `sym` was
    /// found in the index. `None` for a class this file declares.
    pub fn indexed_class_name(&self, sym: SymbolId) -> Option<&IndexName> {
        self.side.as_deref()?.indexed_class_names.get(&sym)
    }

    pub(crate) fn record_class_file(&mut self, sym: SymbolId, file: IndexedFileId) {
        self.side_mut().navigation.class_files.insert(sym, file);
    }

    /// The indexed file declaring the synthesized class symbol `sym`. Kept only
    /// when the analysis context recorded sites.
    pub fn class_file(&self, sym: SymbolId) -> Option<IndexedFileId> {
        self.side
            .as_deref()?
            .navigation
            .class_files
            .get(&sym)
            .copied()
    }

    pub(crate) fn record_member_file(&mut self, sym: SymbolId, file: IndexedFileId) {
        self.side_mut().navigation.member_files.insert(sym, file);
    }

    /// The indexed file of the nearest class that declares the synthesized
    /// inherited member `sym`. Kept only when the analysis context recorded sites.
    pub fn member_file(&self, sym: SymbolId) -> Option<IndexedFileId> {
        self.side
            .as_deref()?
            .navigation
            .member_files
            .get(&sym)
            .copied()
    }

    pub(crate) fn record_field_table(&mut self, sym: SymbolId, table: oxabl_schema::TableId) {
        self.side_mut().navigation.field_tables.insert(sym, table);
    }

    /// The schema table of the synthesized schema field symbol `sym`. Kept only
    /// when the analysis context recorded sites.
    pub fn field_table(&self, sym: SymbolId) -> Option<oxabl_schema::TableId> {
        self.side
            .as_deref()?
            .navigation
            .field_tables
            .get(&sym)
            .copied()
    }

    pub(crate) fn record_like_field_owner(&mut self, span: VirtualSpan, temp_table: SymbolId) {
        self.side_mut()
            .navigation
            .like_field_owners
            .insert(span, temp_table);
    }

    /// The temp-table whose copy of a database field the unqualified name at
    /// `span` is, when the name resolved to one. Kept only when the analysis
    /// context recorded sites.
    pub fn like_field_owner(&self, span: VirtualSpan) -> Option<SymbolId> {
        self.side
            .as_deref()?
            .navigation
            .like_field_owners
            .get(&span)
            .copied()
    }

    pub(crate) fn record_unmodelled_span(&mut self, span: VirtualSpan) {
        self.side_mut().navigation.unmodelled.push(span);
    }

    /// The text the parser skipped without modelling (a statement form it
    /// recognizes but does not model, or the tail of one it models): the names
    /// in it are not sites. Empty unless the analysis context recorded sites.
    pub fn unmodelled_spans(&self) -> &[VirtualSpan] {
        self.side
            .as_deref()
            .map_or(&[], |side| side.navigation.unmodelled.as_slice())
    }

    /// Record that variable `sym` was hoisted out of block scope `block`.
    pub fn record_block_defined(&mut self, sym: SymbolId, block: ScopeId) {
        self.block_defined.insert(sym, block);
    }

    /// The block scope `sym` was hoisted out of, if it is a block-hoisted
    /// variable; `None` otherwise.
    pub fn block_defined_scope(&self, sym: SymbolId) -> Option<ScopeId> {
        self.block_defined.get(&sym).copied()
    }

    /// Whether any declared variable was hoisted out of a block. When `false`,
    /// the block-var-used-outside analysis (LINT0005) has nothing to track.
    pub fn has_block_scoped_var(&self) -> bool {
        !self.block_defined.is_empty()
    }

    /// Record that the declare pass saw a declaration with an explicit class
    /// type, so the resolve pass must run its class-type upgrade walk.
    pub(crate) fn mark_has_class_typed_decl(&mut self) {
        self.has_class_typed_decl = true;
    }

    /// Whether the declare pass saw any declaration with an explicit class
    /// type.
    pub(crate) fn has_class_typed_decl(&self) -> bool {
        self.has_class_typed_decl
    }

    fn records_mut(&mut self) -> &mut RecordLinks {
        self.records.get_or_insert_with(Default::default)
    }

    /// Record that buffer `buffer` is a buffer for temp-table `temp_table`.
    pub(crate) fn record_buffer_for(&mut self, buffer: SymbolId, temp_table: SymbolId) {
        self.records_mut().buffer_for.insert(buffer, temp_table);
    }

    /// Record the field scope, and the `LIKE` source if any, of `temp_table`.
    pub(crate) fn record_temp_table(
        &mut self,
        temp_table: SymbolId,
        fields: ScopeId,
        like: Option<RecordSource>,
    ) {
        let records = self.records_mut();
        records.fields.insert(temp_table, fields);
        if let Some(like) = like {
            records.like.insert(temp_table, like);
        }
    }

    /// Record that the `LIKE` or `FOR` of `sym` names a record that did not
    /// resolve.
    pub(crate) fn record_unlinked(&mut self, sym: SymbolId) {
        self.records_mut().unlinked.insert(sym);
    }

    /// Whether the `LIKE` or `FOR` of the temp-table or buffer `sym` names a
    /// record that did not resolve, so what it reads is not known.
    pub fn is_unlinked(&self, sym: SymbolId) -> bool {
        self.records
            .as_deref()
            .is_some_and(|records| records.unlinked.contains(&sym))
    }

    /// The record buffer-like symbol `sym` reads from: its schema table, the
    /// temp-table itself, or the temp-table a buffer was defined for. `None`
    /// for a buffer whose table is unknown.
    pub fn record_source(&self, sym: SymbolId) -> Option<RecordSource> {
        let symbol = self.get(sym);
        if let Some(tid) = symbol.table_id {
            return Some(RecordSource::Schema(tid));
        }
        if symbol.kind == SymbolKind::TempTable {
            return Some(RecordSource::TempTable(sym));
        }
        let tt = self.records.as_deref()?.buffer_for.get(&sym)?;
        Some(RecordSource::TempTable(*tt))
    }

    /// The temp-table whose records `sym` reads: the temp-table itself, or
    /// the temp-table a buffer was defined for. `None` for a record of a
    /// schema table, and for a buffer whose table is unknown.
    pub fn temp_table_of(&self, sym: SymbolId) -> Option<SymbolId> {
        match self.record_source(sym)? {
            RecordSource::TempTable(temp_table) => Some(temp_table),
            RecordSource::Schema(_) => None,
        }
    }

    /// The scope holding `temp_table`'s own `FIELD` symbols.
    pub fn temp_table_fields(&self, temp_table: SymbolId) -> Option<ScopeId> {
        self.records.as_deref()?.fields.get(&temp_table).copied()
    }

    /// The record `temp_table`'s `LIKE` clause copies, when it names one.
    pub fn temp_table_like(&self, temp_table: SymbolId) -> Option<RecordSource> {
        self.records.as_deref()?.like.get(&temp_table).copied()
    }

    /// Record a declared class type that resolved to no class.
    pub(crate) fn record_unresolved_type(&mut self, entry: UnresolvedTypeRef) {
        assert!(!entry.name.is_empty());
        assert!(entry.span.start < entry.span.end);
        let side = self.side_mut();
        // The names of a `VAR` list each find the one type.
        if side
            .unresolved_types
            .iter()
            .all(|seen| seen.span != entry.span)
        {
            side.unresolved_types.push(entry);
        }
    }

    /// Declared class type names that resolved to no class, in walk order.
    pub fn unresolved_types(&self) -> &[UnresolvedTypeRef] {
        self.side
            .as_deref()
            .map_or(&[], |side| side.unresolved_types.as_slice())
    }

    /// Soften unqualified misses in an include fragment opened alone, whose
    /// includer may supply a `USING`.
    pub(crate) fn soften_fragment_type_misses(&mut self) {
        let Some(side) = self.side.as_deref_mut() else {
            return;
        };
        for entry in &mut side.unresolved_types {
            if entry.reason == crate::UnresolvedReason::AbsentFromWorkspace
                && !entry.name.contains('.')
            {
                entry.reason = crate::UnresolvedReason::External;
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn file(n: u32) -> IndexedFileId {
        IndexedFileId::new(n)
    }

    /// Every ordering of the same answers must leave the same record.
    fn merged(answers: &[ClassLookup]) -> Vec<(String, ClassLookup)> {
        fn permutations(items: &[ClassLookup]) -> Vec<Vec<ClassLookup>> {
            if items.len() <= 1 {
                return vec![items.to_vec()];
            }
            let mut out = Vec::new();
            for i in 0..items.len() {
                let mut rest = items.to_vec();
                let head = rest.remove(i);
                for mut tail in permutations(&rest) {
                    tail.insert(0, head);
                    out.push(tail);
                }
            }
            out
        }
        let name = OxablAtom::from("pkg.base");
        let mut results: Vec<Vec<(String, ClassLookup)>> = Vec::new();
        for order in permutations(answers) {
            let mut table = SymbolTable::new();
            for lookup in order {
                table.record_class_lookup(&name, lookup);
            }
            let mut rows: Vec<(String, ClassLookup)> = table
                .class_lookups()
                .map(|(n, l)| (n.as_ref().to_string(), l))
                .collect();
            rows.sort_by_key(|(_, l)| format!("{l:?}"));
            results.push(rows);
        }
        let first = results[0].clone();
        assert!(
            results.iter().all(|r| *r == first),
            "the record depends on the order of the answers: {results:?}"
        );
        first
    }

    #[test]
    fn a_link_beats_every_miss_in_either_order() {
        let rows = merged(&[
            ClassLookup::Absent,
            ClassLookup::Unknowable,
            ClassLookup::Unusable,
            ClassLookup::Linked(file(3)),
        ]);
        assert_eq!(
            rows,
            vec![("pkg.base".to_string(), ClassLookup::Linked(file(3)))]
        );
    }

    #[test]
    fn spellings_that_linked_to_different_files_keep_both() {
        let rows = merged(&[ClassLookup::Linked(file(2)), ClassLookup::Linked(file(1))]);
        assert_eq!(rows.len(), 2);
        let mut table = SymbolTable::new();
        let name = OxablAtom::from("pkg.base");
        table.record_class_lookup(&name, ClassLookup::Linked(file(2)));
        table.record_class_lookup(&name, ClassLookup::Linked(file(1)));
        assert_eq!(
            table.class_lookup(&name),
            Some(ClassLookup::Linked(file(1))),
            "the single verdict is the lowest file id, whatever order came first"
        );
    }

    #[test]
    fn among_misses_the_most_informative_one_stays() {
        let rows = merged(&[ClassLookup::Absent, ClassLookup::Unknowable]);
        assert_eq!(
            rows,
            vec![("pkg.base".to_string(), ClassLookup::Unknowable)]
        );
        let rows = merged(&[
            ClassLookup::Unknowable,
            ClassLookup::Unusable,
            ClassLookup::Absent,
        ]);
        assert_eq!(rows, vec![("pkg.base".to_string(), ClassLookup::Unusable)]);
    }

    #[test]
    fn the_unusable_file_kept_is_the_lowest_id() {
        let name = OxablAtom::from("pkg.base");
        let mut table = SymbolTable::new();
        table.record_unusable_class_file(&name, file(5));
        table.record_unusable_class_file(&name, file(4));
        table.record_unusable_class_file(&name, file(9));
        assert_eq!(table.unusable_class_file(&name), Some(file(4)));
    }

    fn placeholder(table: &mut SymbolTable) -> SymbolId {
        use crate::{NamespaceId, Symbol, SymbolKind};
        table.insert(Symbol::synthesized(
            OxablAtom::from("m"),
            NamespaceId::Functions,
            SymbolKind::Function,
            VirtualSpan::new(0, 0),
        ))
    }

    fn param(mode: crate::ParamMode) -> CallParam {
        CallParam {
            mode,
            kind: crate::CallParamKind::Buffer,
        }
    }

    #[test]
    fn each_built_in_symbol_reads_its_own_row_and_parameter_list() {
        use crate::ParamMode::{Input, Output};
        let rows: Vec<_> = crate::builtin::Catalog::shipped()
            .members()
            .take(4)
            .collect();
        let mut table = SymbolTable::new();
        let (a, b, other, c, d) = (
            placeholder(&mut table),
            placeholder(&mut table),
            placeholder(&mut table),
            placeholder(&mut table),
            placeholder(&mut table),
        );
        // `a` and `b` are one run with a list each, `other` stands for nothing built in, and
        // `c` and `d` are a second run: a property with no list, then a method with none.
        table.begin_builtin_method(a, rows[0]);
        table.record_builtin_param(param(Input));
        table.record_builtin_param(param(Output));
        table.end_builtin_method();
        table.begin_builtin_method(b, rows[1]);
        table.end_builtin_method();
        table.record_builtin_member(c, rows[2]);
        table.begin_builtin_method(d, rows[3]);
        table.record_builtin_param(param(Output));
        table.end_builtin_method();
        for (sym, row) in [(a, rows[0]), (b, rows[1]), (c, rows[2]), (d, rows[3])] {
            assert_eq!(table.builtin_member(sym), Some(row));
        }
        assert_eq!(table.builtin_member(other), None);
        assert_eq!(
            table.method_params(a),
            Some(&[param(Input), param(Output)][..])
        );
        assert_eq!(table.method_params(b), Some(&[][..]));
        assert_eq!(table.method_params(c), None);
        assert_eq!(table.method_params(d), Some(&[param(Output)][..]));
        assert_eq!(table.method_params(other), None);
    }

    #[test]
    fn rows_recorded_out_of_the_order_of_their_symbols_are_still_found() {
        let rows: Vec<_> = crate::builtin::Catalog::shipped()
            .members()
            .take(3)
            .collect();
        let mut table = SymbolTable::new();
        let syms: Vec<_> = (0..3).map(|_| placeholder(&mut table)).collect();
        table.record_builtin_member(syms[2], rows[2]);
        table.record_builtin_member(syms[0], rows[0]);
        table.record_builtin_member(syms[1], rows[1]);
        for (sym, row) in syms.iter().zip(&rows) {
            assert_eq!(table.builtin_member(*sym), Some(*row));
        }
    }

    #[test]
    fn an_inherited_overload_set_is_read_by_its_anchor() {
        let mut table = SymbolTable::new();
        let syms: Vec<_> = (0..5).map(|_| placeholder(&mut table)).collect();
        table.record_inherited_set(&syms[0..3]);
        table.record_inherited_set(&syms[3..5]);
        assert_eq!(table.method_overloads(syms[0]), Some(&syms[0..3]));
        assert_eq!(table.method_overloads(syms[3]), Some(&syms[3..5]));
        // A member of a set is no anchor, and a symbol of no set has no overloads.
        assert_eq!(table.method_overloads(syms[1]), None);
        let lone = placeholder(&mut table);
        assert_eq!(table.method_overloads(lone), None);
        assert!(table.is_overloaded_method(syms[3]));
    }

    #[test]
    fn the_built_in_member_rows_of_a_file_are_its_uses_sorted_once() {
        let rows: Vec<_> = crate::builtin::Catalog::shipped()
            .members()
            .take(3)
            .collect();
        let mut table = SymbolTable::new();
        for row in [rows[2], rows[0], rows[2], rows[1]] {
            let sym = placeholder(&mut table);
            table.record_builtin_member(sym, row);
        }
        table.record_builtin_uses();
        assert_eq!(table.builtin_uses().members, rows);
    }
}
