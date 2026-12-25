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
use crate::call_modes::{OpenCall, OpenCalls};
use crate::row_types::RowRef;
use crate::signature::ParamMode;
use crate::{
    CallParam, ImportContext, IndexName, IndexedFileId, MemberParam, NamespaceId, ResolvedType,
    ScopeId, UnresolvedReason,
};

/// Dense arena index for a symbol, or the symbol of a built-in type.
///
/// A built-in type of the shipped catalog has one symbol for every file: its id is
/// [`BUILTIN_SYMBOL_BASE`] plus the index of the type ([`SymbolId::builtin`]), and the symbol is
/// in a static slot, made at its first read for the process ([`SymbolTable::get`]). So a file
/// makes no symbol, no atom and no map entry for a built-in type it names, and a reader turns a
/// type into its symbol, and back, with no lookup.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SymbolId(u32);

/// The first id of the symbols of the built-in types. An arena never reaches it
/// ([`SymbolTable::insert`] asserts), and a type index is below `0xFFFF`.
const BUILTIN_SYMBOL_BASE: u32 = 0xFFFF_0000;

/// The first id of the members of the built-in types ([`SymbolId::builtin_member`]): the type in
/// 11 bits, the role in 1 bit and the place of the name in its surface in 16 bits, below
/// [`BUILTIN_SYMBOL_BASE`].
const MEMBER_SYMBOL_BASE: u32 = 0xF000_0000;

impl SymbolId {
    #[inline]
    pub const fn new(n: u32) -> Self {
        SymbolId(n)
    }

    #[inline]
    pub const fn raw(self) -> u32 {
        self.0
    }

    /// The symbol of the built-in type `ty` of the shipped catalog.
    #[inline]
    pub fn builtin(ty: BuiltinTypeId) -> SymbolId {
        assert!(
            ty.index() < 0xFFFF,
            "a type index is below the bound of the format"
        );
        SymbolId(BUILTIN_SYMBOL_BASE + ty.index())
    }

    /// The built-in type whose symbol this is, if it is one.
    #[inline]
    pub fn as_builtin(self) -> Option<BuiltinTypeId> {
        self.0
            .checked_sub(BUILTIN_SYMBOL_BASE)
            .map(BuiltinTypeId::from_index)
    }

    /// The member of the built-in type `ty` at the place `slot` of its surface, as a reference
    /// from outside the type (`outside`) or from the body of a subclass reads it
    /// ([`crate::builtin::sets`]). Every file shares it, as the symbol of a type.
    #[inline]
    pub(crate) fn builtin_member(ty: BuiltinTypeId, slot: u32, outside: bool) -> SymbolId {
        assert!(ty.index() < 1 << 11, "a type index fits 11 bits");
        assert!(slot < 1 << 16, "a place of a surface fits 16 bits");
        SymbolId(MEMBER_SYMBOL_BASE | ty.index() << 17 | u32::from(outside) << 16 | slot)
    }

    /// The type, the place and the role of the member of a built-in type that this id names, if
    /// it names one.
    #[inline]
    pub(crate) fn as_builtin_member(self) -> Option<(BuiltinTypeId, u32, bool)> {
        self.is_builtin_member().then(|| {
            let bits = self.0 - MEMBER_SYMBOL_BASE;
            (
                BuiltinTypeId::from_index(bits >> 17),
                bits & 0xFFFF,
                bits & 1 << 16 != 0,
            )
        })
    }

    /// Whether this id names a member of a built-in type: one subtraction and one test.
    #[inline]
    pub(crate) fn is_builtin_member(self) -> bool {
        self.0.wrapping_sub(MEMBER_SYMBOL_BASE) < BUILTIN_SYMBOL_BASE - MEMBER_SYMBOL_BASE
    }
}

/// The set of the member of a built-in type that `anchor` names ([`SymbolId::builtin_member`]):
/// its rows, with the type as the receiver.
#[inline(never)]
fn shared_overloads(anchor: SymbolId) -> Overloads<'static> {
    let ty = anchor.as_builtin_member().map(|(ty, _, _)| ty);
    assert!(ty.is_some(), "the id of a member of a built-in type");
    let set = crate::builtin::sets::set_of_id(anchor);
    Overloads {
        lone: None,
        own: &[],
        set: &set.rows,
        receiver: ty.map_or(anchor, SymbolId::builtin),
    }
}

/// The symbols of the built-in types, one slot for each type of the shipped catalog, each made
/// at its first read. The slots are zero until then, so they take no space in the binary.
static BUILTIN_TYPE_SYMBOLS: [std::sync::OnceLock<Symbol>; crate::builtin::SHIPPED_TYPE_COUNT] =
    [const { std::sync::OnceLock::new() }; crate::builtin::SHIPPED_TYPE_COUNT];

/// The symbol of the built-in type `ty`: its folded name, in the `Types` namespace, a class or an
/// interface as the catalog says, with no declaration.
#[cold]
fn make_builtin_type_symbol(ty: BuiltinTypeId) -> Symbol {
    let view = crate::builtin::Catalog::shipped().ty(ty);
    let kind = match view.kind() {
        crate::ClassKind::Interface => SymbolKind::Interface,
        crate::ClassKind::Class | crate::ClassKind::Enum => SymbolKind::Class,
    };
    Symbol::synthesized(
        crate::resolve::fold_atom(view.name()),
        crate::NamespaceId::Types,
        kind,
        VirtualSpan::new(0, 0),
    )
}

/// The symbol `id` that is not in an arena: a system handle below `base`, which every file
/// shares, or the symbol of a built-in type.
#[cold]
#[inline(never)]
fn not_in_arena(id: SymbolId, base: u32) -> &'static Symbol {
    if id.raw() < base {
        return crate::builtins::seeded_symbol(id.raw());
    }
    if id.as_builtin_member().is_some() {
        return &crate::builtin::sets::set_of_id(id).symbol;
    }
    match id.as_builtin() {
        Some(ty) => builtin_type_symbol_of(ty),
        None => panic!("symbol {} is not in the table", id.raw()),
    }
}

/// The symbol of the built-in type `ty`, which [`SymbolId::builtin`] names.
fn builtin_type_symbol_of(ty: BuiltinTypeId) -> &'static Symbol {
    let slot = BUILTIN_TYPE_SYMBOLS.get(ty.index() as usize);
    assert!(slot.is_some(), "a built-in type of the shipped catalog");
    match slot {
        Some(slot) => slot.get_or_init(|| make_builtin_type_symbol(ty)),
        None => unreachable!("asserted above"),
    }
}

/// Kind of symbol. Mirrors the parser's declaration variants at the
/// granularity the semantic layer cares about.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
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
        /// The buffer that a `FOR` statement declares for a schema table: its
        /// name stands for the table, so each use of it is a use of the table.
        const DEFAULT_RECORD = 1 << 24;
        /// A value that the header of `TRIGGER PROCEDURE FOR ASSIGN` names. The
        /// event fixes the header, so never using the value is not a defect.
        const TRIGGER_VALUE = 1 << 25;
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

// The size of a symbol is locked: a file has one for each declaration. The check
// runs on 64-bit targets only. Raise the bound only on purpose.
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
    /// The number of ids below the arena: the system handles that [`Self::seed_builtins`] gave
    /// the table, which every file shares ([`crate::builtins::seeded_symbol`]). The symbol
    /// `base + i` is the arena's `i`, so a file copies no symbol of a system handle.
    base: u32,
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
    /// The calls that the resolve pass left for [`crate::call_modes::settle`]. Inline, so that
    /// a file with few of them allocates nothing.
    open_calls: OpenCalls,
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
    /// The temp-tables and buffers whose table is one of two or more databases
    /// and is not known.
    not_known: FxHashSet<SymbolId>,
}

/// The built-in types and member rows that a file uses: what the resolve pass minted a symbol
/// for, each list sorted by id.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct BuiltinUses {
    pub types: Vec<BuiltinTypeId>,
    pub members: Vec<BuiltinMemberId>,
}

/// One declaration of an overload set: a symbol of the file, or a row of the built-in catalog.
///
/// A row has no symbol of its own. The anchor of a built-in name stands for its first row, and
/// the other rows of the name are only rows: a reader turns one into a type or a parameter list
/// when it needs it ([`SymbolTable::overload_type`], [`SymbolTable::overload_params`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Overload {
    Symbol(SymbolId),
    Row(RowRef),
}

/// The declarations of the overload set of an anchor ([`SymbolTable::overloads`]): the own set
/// of a local method (or the anchor alone), then the declarations it inherits, or the set of an
/// inherited member. `receiver` is the class whose member the set is, the type of a row that
/// returns the type of its receiver.
#[derive(Debug, Clone, Copy)]
pub struct Overloads<'a> {
    /// The anchor, when it has no own set.
    lone: Option<SymbolId>,
    own: &'a [SymbolId],
    set: &'a [Overload],
    receiver: SymbolId,
}

impl<'a> Overloads<'a> {
    /// The number of declarations.
    pub fn len(&self) -> usize {
        usize::from(self.lone.is_some()) + self.own.len() + self.set.len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// The class whose member the set is.
    pub fn receiver(&self) -> SymbolId {
        self.receiver
    }

    /// The declarations that the set inherits: every declaration of the set of an inherited
    /// member, or the ones that a local method inherits beside its own set.
    #[inline]
    pub fn inherited(&self) -> &'a [Overload] {
        self.set
    }

    /// The number of rows of the catalog in the set: the own set of a local method is symbols.
    #[inline]
    pub fn row_count(&self) -> usize {
        self.set
            .iter()
            .filter(|overload| matches!(overload, Overload::Row(_)))
            .count()
    }

    /// The declaration at `at`, in the order of the set.
    pub fn get(&self, at: usize) -> Option<Overload> {
        let lone = usize::from(self.lone.is_some());
        if at < lone {
            return self.lone.map(Overload::Symbol);
        }
        let at = at - lone;
        match self.own.get(at) {
            Some(&sym) => Some(Overload::Symbol(sym)),
            None => self.set.get(at - self.own.len()).copied(),
        }
    }

    /// The declarations, in the order of the set.
    pub fn iter(&self) -> OverloadIter<'a> {
        OverloadIter { set: *self, at: 0 }
    }

    /// The symbols of the set: a row has none.
    pub fn symbols(&self) -> impl Iterator<Item = SymbolId> + use<'a> {
        self.iter().filter_map(|overload| match overload {
            Overload::Symbol(sym) => Some(sym),
            Overload::Row(_) => None,
        })
    }

    /// The rows of the set.
    pub fn rows(&self) -> impl Iterator<Item = BuiltinMemberId> + use<'a> {
        self.iter().filter_map(|overload| match overload {
            Overload::Row(row) => Some(row.member()),
            Overload::Symbol(_) => None,
        })
    }
}

/// The iterator of [`Overloads::iter`].
#[derive(Debug, Clone)]
pub struct OverloadIter<'a> {
    set: Overloads<'a>,
    at: usize,
}

impl Iterator for OverloadIter<'_> {
    type Item = Overload;

    #[inline]
    fn next(&mut self) -> Option<Overload> {
        let next = self.set.get(self.at)?;
        self.at += 1;
        Some(next)
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let left = self.set.len() - self.at;
        (left, Some(left))
    }
}

impl ExactSizeIterator for OverloadIter<'_> {}

/// The overload sets of the inherited members that the resolve pass minted, and the inherited
/// declarations of the local methods. All of them are in one shared vector, so a member that
/// has many candidates (`JsonObject:Add` has 17) costs one push for each and no allocation of
/// its own, and no symbol has an entry in a hash table for it.
#[derive(Debug, Default)]
struct InheritedSets {
    /// Each inherited member that has more than one declaration or stands for a built-in row:
    /// its anchor, and where its declarations are in `members`. Sorted by anchor: symbols are
    /// minted in the order of their ids.
    sets: Vec<SetRecord>,
    /// The inherited declarations of each local method that has some, sorted by the local
    /// anchor.
    extras: Vec<SetRecord>,
    /// The declarations of all the sets, one run for each. The first declaration of the set of
    /// an inherited member is its anchor, or the row that its anchor stands for.
    members: Vec<Overload>,
}

/// A run of [`InheritedSets::members`] and its anchor.
#[derive(Debug, Clone, Copy)]
struct SetRecord {
    anchor: u32,
    at: u32,
    len: u32,
    /// The class whose member the set is.
    receiver: u32,
}

// A file keeps one record for each inherited member it names: keep it four words.
const _: () = assert!(std::mem::size_of::<SetRecord>() == 16);
const _: () = assert!(std::mem::size_of::<Overload>() == 8);

/// The declarations that the first set of built-in rows of a file takes room for (a kilobyte),
/// so the shared vector of most files is one allocation: a file that calls a few methods of
/// built-in types with many overloads has some tens of them.
const MEMBERS_UP_FRONT: usize = 128;

/// The symbols that the arena of a seeded table takes room for: 4 KiB of 64-byte symbols, the
/// room that the copies of the 49 system handles took.
const ARENA_UP_FRONT: usize = 64;

/// The sets that the records of a file take room for at the first one: 256 bytes, the members
/// that a file of a few calls of built-in methods names.
const RECORDS_UP_FRONT: usize = 16;

/// Take room for [`RECORDS_UP_FRONT`] records in an empty list, once for each file.
#[cold]
#[inline(never)]
fn reserve_records(records: &mut Vec<SetRecord>) {
    records.reserve_exact(RECORDS_UP_FRONT);
}

/// The members of built-in types that the list of [`SymbolSideMaps::builtin_members`] holds
/// before it grows.
const BUILTIN_MEMBERS_UP_FRONT: usize = 16;

/// The built-in types that the table of [`SymbolSideMaps::builtin_types`] holds before it grows.
const BUILTIN_TYPES_UP_FRONT: usize = 8;

/// A place in a shared vector of [`InheritedSets`]. A file has far fewer than `u32::MAX`
/// symbols, so the place saturates only on a table that cannot exist.
fn position(len: usize) -> u32 {
    u32::try_from(len).unwrap_or(u32::MAX)
}

impl SetRecord {
    fn find(records: &[SetRecord], anchor: SymbolId) -> Option<SetRecord> {
        let at = records
            .binary_search_by_key(&anchor.raw(), |set| set.anchor)
            .ok()?;
        records.get(at).copied()
    }
}

impl InheritedSets {
    /// The declarations of the run of `record`.
    fn run(&self, record: SetRecord) -> &[Overload] {
        let start = record.at as usize;
        self.members
            .get(start..start + record.len as usize)
            .unwrap_or(&[])
    }

    /// Add a run for `anchor` to `members` and its record to `records` (`sets` or `extras`).
    fn push(&mut self, extras: bool, anchor: SymbolId, members: &[Overload], receiver: SymbolId) {
        assert!(!members.is_empty(), "a set has a declaration");
        // The first set of built-in rows takes room for the others: a file that names a member of
        // a built-in type names a few, with many overloads.
        if self.members.capacity() < MEMBERS_UP_FRONT
            && matches!(members.first(), Some(Overload::Row(_)))
        {
            self.members
                .reserve(MEMBERS_UP_FRONT.max(self.members.len() + members.len()));
        }
        let record = SetRecord {
            anchor: anchor.raw(),
            at: position(self.members.len()),
            len: position(members.len()),
            receiver: receiver.raw(),
        };
        self.members.extend_from_slice(members);
        self.insert_record(extras, record);
    }

    /// Add `record` to `records` (`sets` or `extras`), in the order of the anchors.
    #[inline]
    fn insert_record(&mut self, extras: bool, record: SetRecord) {
        let records = if extras {
            &mut self.extras
        } else {
            &mut self.sets
        };
        if records.capacity() == 0 {
            reserve_records(records);
        }
        // Symbols are minted in id order, so a record is almost always the last one.
        if records
            .last()
            .is_none_or(|last| last.anchor < record.anchor)
        {
            records.push(record);
            return;
        }
        let place = records.partition_point(|set| set.anchor < record.anchor);
        assert!(
            records
                .get(place)
                .is_none_or(|set| set.anchor != record.anchor),
            "an anchor has one set"
        );
        records.insert(place, record);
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
    /// The parameter modes of each user function that has an `OUTPUT` or `INPUT-OUTPUT`
    /// parameter.
    write_back_modes: FxHashMap<SymbolId, Box<[ParamMode]>>,
    /// The same lists with their class names resolved in this file, for local
    /// methods and for the candidates of a workspace method.
    method_params: FxHashMap<SymbolId, Arc<[CallParam]>>,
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
    /// Whether the file calls `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE`
    /// with a name that is not one string literal, so the call can read any
    /// sequence.
    computed_sequence_call: bool,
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
    /// The built-in types that the file names, in the order of the walk, with no repeat of the
    /// type just before ([`SymbolTable::record_builtin_type_use`]).
    builtin_types: Vec<BuiltinTypeId>,
    /// The overload sets and the built-in member rows of the inherited members.
    inherited_sets: InheritedSets,
    /// The members of built-in types that the file named from outside a type
    /// ([`SymbolId::builtin_member`]), sorted: every file shares their sets.
    builtin_members: Vec<SymbolId>,
    /// The built-in types and member rows that the file uses.
    builtin_uses: std::sync::OnceLock<BuiltinUses>,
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

impl SymbolSideMaps {
    /// The built-in uses of [`SymbolTable::builtin_uses`].
    fn collect_builtin_uses(&self) -> BuiltinUses {
        let mut types: Vec<BuiltinTypeId> = self.builtin_types.clone();
        types.sort_unstable();
        types.dedup();
        let all = &self.inherited_sets.members;
        let mut members: Vec<BuiltinMemberId> = Vec::with_capacity(all.len());
        let shared = self
            .builtin_members
            .iter()
            .flat_map(|&id| crate::builtin::sets::set_of_id(id).rows.iter());
        for member in all.iter().chain(shared) {
            if let Overload::Row(row) = member {
                members.push(row.member());
            }
        }
        members.sort_unstable();
        members.dedup();
        BuiltinUses { types, members }
    }

    /// Whether the file knows the built-in type `ty` ([`SymbolTable::builtin_type_symbol`]): it
    /// names it, or a class type of a row of its sets is `ty`.
    fn knows_builtin_type(&self, ty: BuiltinTypeId) -> bool {
        if self.builtin_types.contains(&ty) {
            return true;
        }
        let mut known = false;
        let shared = self
            .builtin_members
            .iter()
            .flat_map(|&id| crate::builtin::sets::set_of_id(id).rows.iter());
        for member in self.inherited_sets.members.iter().chain(shared) {
            if let Overload::Row(row) = member {
                crate::row_types::row_class_types(row.member(), &mut |named| {
                    known |= named == ty;
                });
            }
            if known {
                return true;
            }
        }
        false
    }

    /// [`SymbolTable::overloads`] of an anchor that has a set or an own overload set. The member
    /// of a built-in type that every file shares is asked here: a file that names one has side
    /// maps ([`SymbolTable::note_builtin_member`]).
    #[inline]
    fn overloads(&self, anchor: SymbolId) -> Option<Overloads<'_>> {
        let sets = &self.inherited_sets;
        if !sets.sets.is_empty()
            && let Some(record) = SetRecord::find(&sets.sets, anchor)
        {
            return Some(Overloads {
                lone: None,
                own: &[],
                set: sets.run(record),
                receiver: SymbolId(record.receiver),
            });
        }
        if anchor.is_builtin_member() {
            return Some(shared_overloads(anchor));
        }
        let own = (!self.method_overloads.is_empty())
            .then(|| self.method_overloads.get(&anchor))
            .flatten();
        let extra = (!sets.extras.is_empty())
            .then(|| SetRecord::find(&sets.extras, anchor))
            .flatten();
        if own.is_none() && extra.is_none() {
            return None;
        }
        let (set, receiver) = extra.map_or((&[][..], anchor), |record| {
            (sets.run(record), SymbolId(record.receiver))
        });
        Some(Overloads {
            lone: own.is_none().then_some(anchor),
            own: own.map_or(&[], Vec::as_slice),
            set,
            receiver,
        })
    }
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

// The size of a site is locked: the file has one for each name it writes. The
// check runs on 64-bit targets only. Raise the bound only on purpose.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Site>() <= 32);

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

    /// Number of symbols: the seeded system handles and the arena.
    pub fn len(&self) -> usize {
        self.base as usize + self.arena.len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// The place in the arena of the symbol `id`. An id below the base (a system handle) wraps
    /// to a place that no arena has, as an id of a built-in type is past the end.
    #[inline]
    fn arena_index(&self, id: SymbolId) -> usize {
        id.raw().wrapping_sub(self.base) as usize
    }

    /// Insert a symbol; the returned id is stable within this table.
    #[inline]
    pub fn insert(&mut self, symbol: Symbol) -> SymbolId {
        // An arena of 0xFFFF_0000 symbols would hold 256 GB: it stays below the built-in ids.
        debug_assert!(self.len() < MEMBER_SYMBOL_BASE as usize);
        let id = SymbolId::new(self.base + self.arena.len() as u32);
        self.arena.push(symbol);
        id
    }

    /// Give the table the `count` system handles of [`crate::builtins::seed`] as its first ids:
    /// their symbols are shared by every file ([`crate::builtins::seeded_symbol`]), so nothing
    /// is copied, and the arena takes the ids after them.
    pub(crate) fn seed_builtins(&mut self, count: usize) {
        assert!(self.is_empty(), "seed_builtins requires an empty table");
        let base = u32::try_from(count);
        assert!(base.is_ok(), "the system handles are a few dozen");
        self.base = base.unwrap_or(0);
        // The room that the copies of the handles took before they were shared: a small file
        // declares its symbols with no growth.
        self.arena.reserve(ARENA_UP_FRONT);
    }

    /// The symbols of the arena, in the order of the ids: every symbol but the seeded system
    /// handles, which declare nothing and are shared by every file.
    pub fn file_symbols(&self) -> impl Iterator<Item = (SymbolId, &Symbol)> {
        let base = self.base;
        self.arena
            .iter()
            .enumerate()
            .map(move |(i, s)| (SymbolId::new(base + i as u32), s))
    }

    /// The symbol `id`: of the arena, or of a built-in type ([`SymbolId::builtin`]).
    #[inline]
    pub fn get(&self, id: SymbolId) -> &Symbol {
        match self.arena.get(self.arena_index(id)) {
            Some(symbol) => symbol,
            None => not_in_arena(id, self.base),
        }
    }

    /// The symbol `id` of the arena. The symbol of a built-in type is shared by every file and
    /// does not change.
    #[inline]
    pub fn get_mut(&mut self, id: SymbolId) -> &mut Symbol {
        debug_assert!(
            id.as_builtin().is_none() && id.raw() >= self.base,
            "a built-in type symbol and a system handle do not change"
        );
        let at = self.arena_index(id);
        &mut self.arena[at]
    }

    /// The symbol `id` of the arena, `None` for the symbol of a built-in type, which every file
    /// shares and which does not change.
    #[inline]
    pub(crate) fn arena_mut(&mut self, id: SymbolId) -> Option<&mut Symbol> {
        let at = self.arena_index(id);
        self.arena.get_mut(at)
    }

    /// Every symbol of the table in the order of the ids: the seeded system handles, then the
    /// arena ([`Self::file_symbols`]).
    pub fn iter(&self) -> impl Iterator<Item = (SymbolId, &Symbol)> {
        let seeded = &crate::builtins::seeded_symbols()[..self.base as usize];
        let seeded = (0..).map(SymbolId::new).zip(seeded);
        seeded.chain(self.file_symbols())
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

    pub(crate) fn record_write_back_modes(&mut self, sym: SymbolId, modes: Box<[ParamMode]>) {
        self.side_mut().write_back_modes.insert(sym, modes);
    }

    /// The parameter modes of the user function `sym`, or `None` when it writes back none.
    pub(crate) fn write_back_modes(&self, sym: SymbolId) -> Option<&[ParamMode]> {
        self.side
            .as_deref()?
            .write_back_modes
            .get(&sym)
            .map(|modes| &**modes)
    }

    pub(crate) fn push_open_call(&mut self, call: OpenCall) {
        self.open_calls.push(call);
    }

    pub(crate) fn take_open_calls(&mut self) -> OpenCalls {
        std::mem::take(&mut self.open_calls)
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
    /// `None` when it is not known. A row of the catalog has no symbol and no stored list:
    /// [`Self::overload_params`] reads it.
    pub fn method_params(&self, sym: SymbolId) -> Option<&[CallParam]> {
        let side = self.side.as_deref()?;
        side.method_params.get(&sym).map(|params| &**params)
    }

    /// Keep the inherited declarations of the name of the local method `anchor`, of the class
    /// `receiver`. Nothing is kept for an empty list.
    pub(crate) fn record_inherited_candidates(
        &mut self,
        anchor: SymbolId,
        members: &[Overload],
        receiver: SymbolId,
    ) {
        if !members.is_empty() {
            self.side_mut()
                .inherited_sets
                .push(true, anchor, members, receiver);
        }
    }

    /// The inherited declarations of the name of the local method `anchor`,
    /// which the overload pick reads with its own overload set.
    pub fn inherited_candidates(&self, anchor: SymbolId) -> &[Overload] {
        self.inherited_extra(anchor).map_or(&[], |(set, _)| set)
    }

    /// [`Self::inherited_candidates`] and the class whose they are.
    fn inherited_extra(&self, anchor: SymbolId) -> Option<(&[Overload], SymbolId)> {
        let sets = &self.side.as_deref()?.inherited_sets;
        if sets.extras.is_empty() {
            return None;
        }
        let record = SetRecord::find(&sets.extras, anchor)?;
        Some((sets.run(record), SymbolId(record.receiver)))
    }

    pub(crate) fn has_inherited_candidates(&self, anchor: SymbolId) -> bool {
        self.inherited_extra(anchor).is_some()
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
        // `overload_set_data_type` reads the own set of a method only.
        assert!(
            self.get(anchor).kind == SymbolKind::Function,
            "a set of methods"
        );
        let members = self
            .side_mut()
            .method_overloads
            .entry(anchor)
            .or_insert_with(|| vec![anchor]);
        members.push(member);
    }

    /// Keep the declarations of the inherited member `anchor` of the class `receiver`: the first
    /// is the anchor itself, or the built-in row that the anchor stands for. One record for the
    /// set, with no allocation of its own. A set of one symbol is not kept: the anchor alone says
    /// all of it.
    #[inline]
    pub(crate) fn record_inherited_set(
        &mut self,
        anchor: SymbolId,
        members: &[Overload],
        receiver: SymbolId,
    ) {
        assert!(
            matches!(members.first(), Some(Overload::Row(_)))
                || members.first() == Some(&Overload::Symbol(anchor)),
            "the first declaration of a set is its anchor"
        );
        if let [Overload::Symbol(_)] = members {
            return;
        }
        // `overload_set_data_type` reads the set of an inherited member or a method only.
        debug_assert!(self.may_have_set(anchor));
        self.side_mut()
            .inherited_sets
            .push(false, anchor, members, receiver);
    }

    /// The set of the inherited member `anchor`, and the class whose member it is.
    fn inherited_set(&self, anchor: SymbolId) -> Option<(&[Overload], SymbolId)> {
        if anchor.is_builtin_member() {
            let set = shared_overloads(anchor);
            return Some((set.set, set.receiver));
        }
        let sets = &self.side.as_deref()?.inherited_sets;
        if sets.sets.is_empty() {
            return None;
        }
        let record = SetRecord::find(&sets.sets, anchor)?;
        Some((sets.run(record), SymbolId(record.receiver)))
    }

    /// The declarations of the overload set of a method declared in this file: the anchor and
    /// the other declarations of its name in its scope. `None` for an anchor with no other
    /// declaration, and for an inherited member ([`Self::overloads`] reads every set).
    #[inline]
    pub fn method_overloads(&self, anchor: SymbolId) -> Option<&[SymbolId]> {
        let side = self.side.as_deref()?;
        side.method_overloads.get(&anchor).map(Vec::as_slice)
    }

    /// Every declaration that a reference to `anchor` may reach: the set of an inherited member,
    /// or the own set of a local method (the anchor alone when it has none) and the declarations
    /// that its class inherits.
    #[inline]
    pub fn overloads(&self, anchor: SymbolId) -> Overloads<'_> {
        let lone = Overloads {
            lone: Some(anchor),
            own: &[],
            set: &[],
            receiver: anchor,
        };
        let Some(side) = self.side.as_deref() else {
            return lone;
        };
        side.overloads(anchor).unwrap_or(lone)
    }

    pub fn is_overloaded_method(&self, anchor: SymbolId) -> bool {
        self.overloads(anchor).len() > 1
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
    /// Whether `sym` may anchor an overload set: an inherited member or a method (asserted where
    /// each set is recorded).
    #[inline]
    fn may_have_set(&self, sym: SymbolId) -> bool {
        let symbol = self.get(sym);
        symbol.kind == SymbolKind::Function || symbol.flags.contains(SymbolFlags::INHERITED)
    }

    #[inline]
    pub fn overload_set_data_type(&self, anchor: SymbolId) -> Option<ResolvedType> {
        // Any reference that cannot anchor a set costs no call and no search.
        if self.side.is_none() || !self.may_have_set(anchor) {
            return None;
        }
        self.set_data_type(anchor)
    }

    /// [`Self::overload_set_data_type`] of an anchor that may have a set.
    #[inline(never)]
    fn set_data_type(&self, anchor: SymbolId) -> Option<ResolvedType> {
        // The set of an inherited member, or the own set of a local method: the declarations
        // that a local method inherits are no part of this judgement.
        let side = self.side.as_deref()?;
        debug_assert!(self.may_have_set(anchor));
        let sets = &side.inherited_sets;
        let set = match (!sets.sets.is_empty())
            .then(|| SetRecord::find(&sets.sets, anchor))
            .flatten()
        {
            _ if anchor.is_builtin_member() => shared_overloads(anchor),
            Some(record) => Overloads {
                lone: None,
                own: &[],
                set: sets.run(record),
                receiver: SymbolId(record.receiver),
            },
            None => Overloads {
                lone: None,
                own: side.method_overloads.get(&anchor)?,
                set: &[],
                receiver: anchor,
            },
        };
        if set.len() <= 1 {
            return None;
        }
        let mut folded: Option<ResolvedType> = None;
        for member in set.iter() {
            // A member with no declared type is `VOID` or names no type; it
            // cannot agree with a typed sibling, so the set is unknowable.
            let Some(ty) = self.overload_type(member, set.receiver()) else {
                return Some(ResolvedType::Unknown);
            };
            match &folded {
                None => folded = Some(ty),
                Some(seen) if *seen == ty => {}
                Some(_) => return Some(ResolvedType::Unknown),
            }
        }
        Some(folded.unwrap_or(ResolvedType::Unknown))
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

    /// Record a call of `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE` that can
    /// read any sequence.
    pub fn record_computed_sequence_call(&mut self) {
        self.side_mut().computed_sequence_call = true;
    }

    /// Whether the file calls `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE`
    /// with a name that can be any sequence. A call whose operand is one string
    /// literal names that sequence and no other.
    pub fn has_computed_sequence_call(&self) -> bool {
        self.side
            .as_deref()
            .is_some_and(|side| side.computed_sequence_call)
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

    /// Record that the file names the built-in type `ty`: the types of [`Self::builtin_uses`].
    /// A type that the file names again is recorded again, and the list is sorted when a reader
    /// asks for it.
    pub(crate) fn record_builtin_type_use(&mut self, ty: BuiltinTypeId) {
        let side = self.side_mut();
        // A file names a few built-in types: one allocation holds them.
        if side.builtin_types.capacity() == 0 {
            side.builtin_types.reserve(BUILTIN_TYPES_UP_FRONT);
        }
        if side.builtin_types.last() != Some(&ty) {
            side.builtin_types.push(ty);
        }
    }

    /// The symbol of the built-in type `ty` ([`SymbolId::builtin`]) when the file knows the type:
    /// it names it, or a row of one of its overload sets names it (the type of the row, the owner
    /// of an enum value, the type of a parameter of a method). A reader of the constructors of a
    /// type (`CL006`, signature help) reads a parameter of another type as `Unknown`. Each call
    /// reads the rows of the sets: only those readers ask, a few times for each file.
    pub fn builtin_type_symbol(&self, ty: BuiltinTypeId) -> Option<SymbolId> {
        let side = self.side.as_deref()?;
        side.knows_builtin_type(ty).then(|| SymbolId::builtin(ty))
    }

    /// The documented built-in class that `sym` is, or that its declaration names as its
    /// type. `None` for any other symbol.
    pub fn builtin_type(&self, sym: SymbolId) -> Option<BuiltinTypeId> {
        if let Some(ty) = sym.as_builtin() {
            return Some(ty);
        }
        self.side.as_deref()?.builtin.get(&sym).copied()
    }

    /// The row of the catalog that the member symbol `sym` stands for: the first row of the
    /// built-in member that it anchors. `None` for any other symbol.
    pub fn builtin_member(&self, sym: SymbolId) -> Option<BuiltinMemberId> {
        match self.inherited_set(sym)?.0.first()? {
            Overload::Row(row) => Some(row.member()),
            Overload::Symbol(_) => None,
        }
    }

    /// Forget the built-in uses that a reader asked for: a resolve pass over the table makes
    /// new sets.
    #[inline]
    pub(crate) fn forget_builtin_uses(&mut self) {
        if let Some(side) = self.side.as_deref_mut() {
            side.builtin_uses.take();
        }
    }

    /// The built-in types and member rows that the file uses, each sorted by id: the keys that
    /// the workspace pass keeps for find references of a built-in name. Made at the first call,
    /// from the types that have a symbol and the rows of the overload sets, so a run that does
    /// not ask (`oxabl check`) pays nothing for them.
    pub fn builtin_uses(&self) -> &BuiltinUses {
        static NONE: BuiltinUses = BuiltinUses {
            types: Vec::new(),
            members: Vec::new(),
        };
        self.side.as_deref().map_or(&NONE, |side| {
            side.builtin_uses
                .get_or_init(|| side.collect_builtin_uses())
        })
    }

    /// Note that the file named the member `id` of a built-in type ([`SymbolId::builtin_member`]),
    /// for its built-in uses.
    pub(crate) fn note_builtin_member(&mut self, id: SymbolId) {
        debug_assert!(id.as_builtin_member().is_some());
        let members = &mut self.side_mut().builtin_members;
        if let Err(at) = members.binary_search_by_key(&id.raw(), |m| m.raw()) {
            // A file that names one member of a built-in type names a few: room for them at the
            // first, in one allocation.
            if members.capacity() == 0 {
                members.reserve(BUILTIN_MEMBERS_UP_FRONT);
            }
            members.insert(at, id);
        }
    }

    /// The built-in type that the class or interface symbol `sym` stands for. `None` for a
    /// declaration of that type, and for any other symbol.
    #[inline]
    pub fn builtin_class(&self, sym: SymbolId) -> Option<BuiltinTypeId> {
        sym.as_builtin()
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

    /// Whether the declare pass made a default buffer of a table
    /// ([`SymbolFlags::DEFAULT_RECORD`]).
    pub(crate) fn has_default_record(&self) -> bool {
        self.arena
            .iter()
            .any(|symbol| symbol.flags.contains(SymbolFlags::DEFAULT_RECORD))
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

    /// Replace the schema table that the `LIKE` of `temp_table` names, with
    /// `None` when it is not known.
    pub(crate) fn relink_temp_table(
        &mut self,
        temp_table: SymbolId,
        table: Option<oxabl_schema::TableId>,
    ) {
        assert!(self.get(temp_table).kind == SymbolKind::TempTable);
        let records = self.records_mut();
        match table {
            Some(table) => {
                records.like.insert(temp_table, RecordSource::Schema(table));
                records.unlinked.remove(&temp_table);
                records.not_known.remove(&temp_table);
            }
            None => {
                records.like.remove(&temp_table);
                records.unlinked.insert(temp_table);
                records.not_known.insert(temp_table);
            }
        }
    }

    /// Record that the table of `sym` is not known.
    pub(crate) fn record_not_known(&mut self, sym: SymbolId) {
        self.records_mut().not_known.insert(sym);
    }

    /// Whether the table of `sym` is not known.
    pub(crate) fn is_not_known(&self, sym: SymbolId) -> bool {
        self.records
            .as_deref()
            .is_some_and(|records| records.not_known.contains(&sym))
    }

    /// Whether any record of the file has a table that is not known.
    pub(crate) fn has_not_known(&self) -> bool {
        self.records
            .as_deref()
            .is_some_and(|records| !records.not_known.is_empty())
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

    /// Whether a temp-table of the file has a `LIKE` clause that names a record.
    pub(crate) fn has_temp_table_like(&self) -> bool {
        self.records
            .as_deref()
            .is_some_and(|records| !records.like.is_empty())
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
                .map(|(n, l)| (n.as_str().to_string(), l))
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

    fn rows(count: usize) -> Vec<BuiltinMemberId> {
        crate::builtin::Catalog::shipped()
            .members()
            .take(count)
            .collect()
    }

    #[test]
    fn an_anchor_stands_for_the_first_row_of_its_set() {
        let rows = rows(4);
        let mut table = SymbolTable::new();
        let (a, b, other, c) = (
            placeholder(&mut table),
            placeholder(&mut table),
            placeholder(&mut table),
            placeholder(&mut table),
        );
        let receiver = placeholder(&mut table);
        // `a` anchors three rows, `b` one row, `other` stands for nothing built in, and `c`
        // anchors a workspace symbol followed by a row.
        let row = |at: usize| Overload::Row(RowRef::new(rows[at]));
        let set_a = [row(0), row(1), row(2)];
        table.record_inherited_set(a, &set_a, receiver);
        table.record_inherited_set(b, &[row(3)], receiver);
        table.record_inherited_set(c, &[Overload::Symbol(c), row(3)], receiver);
        assert_eq!(table.builtin_member(a), Some(rows[0]));
        assert_eq!(table.builtin_member(b), Some(rows[3]));
        assert_eq!(table.builtin_member(other), None);
        assert_eq!(table.builtin_member(c), None);
        let read: Vec<Overload> = table.overloads(a).iter().collect();
        assert_eq!(read, set_a);
        assert_eq!(table.overloads(a).receiver(), receiver);
        assert_eq!(table.overloads(b).len(), 1);
        // A symbol of no set is its own set of one.
        let lone: Vec<Overload> = table.overloads(other).iter().collect();
        assert_eq!(lone, [Overload::Symbol(other)]);
        assert!(table.is_overloaded_method(a));
        assert!(!table.is_overloaded_method(b));
        assert!(table.is_overloaded_method(c));
    }

    #[test]
    fn sets_recorded_out_of_the_order_of_their_anchors_are_still_found() {
        let rows = rows(3);
        let mut table = SymbolTable::new();
        let syms: Vec<_> = (0..3).map(|_| placeholder(&mut table)).collect();
        for at in [2, 0, 1] {
            let row = Overload::Row(RowRef::new(rows[at]));
            table.record_inherited_set(syms[at], &[row], syms[at]);
        }
        for (sym, row) in syms.iter().zip(&rows) {
            assert_eq!(table.builtin_member(*sym), Some(*row));
        }
    }

    #[test]
    fn a_set_of_one_symbol_is_not_kept_and_the_inherited_candidates_follow_the_own_set() {
        let mut table = SymbolTable::new();
        let syms: Vec<_> = (0..4).map(|_| placeholder(&mut table)).collect();
        table.record_inherited_set(syms[0], &[Overload::Symbol(syms[0])], syms[3]);
        assert_eq!(table.overloads(syms[0]).len(), 1);
        assert!(!table.has_inherited_candidates(syms[0]));
        table.record_method_overload(syms[1], syms[2]);
        let extra = [Overload::Symbol(syms[0])];
        table.record_inherited_candidates(syms[1], &extra, syms[3]);
        assert_eq!(table.inherited_candidates(syms[1]), extra);
        let read: Vec<Overload> = table.overloads(syms[1]).iter().collect();
        assert_eq!(
            read,
            [
                Overload::Symbol(syms[1]),
                Overload::Symbol(syms[2]),
                Overload::Symbol(syms[0])
            ]
        );
        assert_eq!(table.overloads(syms[1]).receiver(), syms[3]);
    }

    #[test]
    fn the_built_in_member_rows_of_a_file_are_its_uses_sorted_once() {
        let rows = rows(3);
        let mut table = SymbolTable::new();
        let receiver = placeholder(&mut table);
        for set in [[rows[2], rows[0]], [rows[2], rows[1]]] {
            let sym = placeholder(&mut table);
            let members = set.map(|row| Overload::Row(RowRef::new(row)));
            table.record_inherited_set(sym, &members, receiver);
        }
        assert_eq!(table.builtin_uses().members, rows);
    }
}
