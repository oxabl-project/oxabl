//! The workspace index seam: what the semantic layer may ask about a name
//! that does not live in the file being analyzed.
//!
//! The index is defined here, *below* every implementation, for the same
//! reason [`Schema`](oxabl_schema::Schema) is defined below its loader: the
//! answers are spelled in semantic vocabulary ([`SymbolKind`],
//! [`ResolvedType`]), so a trait defined beneath this crate could not name its
//! own return types, and a trait defined above it could not be consumed by the
//! resolve pass without a dependency cycle. Fact extraction, the batch cache,
//! and the language server's salsa-backed cache all sit above and implement
//! [`WorkspaceIndex`].
//!
//! Three properties are load-bearing and every implementation owes them:
//!
//! 1. **Every query is total.** There is no error case — an answer is
//!    [`IndexAnswer::Found`], [`IndexAnswer::NotFound`], or
//!    [`IndexAnswer::Unknowable`]. A file that could not be read or parsed is
//!    *not found* (a broken file is knowably unusable); a name whose target
//!    can only be decided at run time is *unknowable*. That is why a caching
//!    implementation never has to model failure.
//!
//!    Totality is about *answers*, not about unwinding: it is **not** licence
//!    to catch panics. In this workspace salsa's `Cancelled` travels as a panic
//!    payload, so an implementation that wrapped its lookups in a guard would
//!    convert a cancelled recompute into `NotFound` and freeze a buffer on
//!    stale results. Cancellation must propagate. This is the same reason
//!    `LintPipeline::expand`/`collect` are deliberately unguarded — see
//!    `oxabl_pipeline/src/lint.rs`.
//! 2. **Each query is keyed by one name.** A class's answer does not depend on
//!    any other class's file, so an incremental implementation gets early
//!    cutoff per key: editing one file's method body cannot invalidate an
//!    unrelated class's member list.
//! 3. **Keys are cheap.** [`IndexName`] wraps two interned atoms — the
//!    case-folded name, which is its whole identity for `Eq`/`Hash`, and the
//!    spelling the source used, which is what a file path must be derived from.
//!    Both are hashable and `Clone`-by-refcount-bump, and construction touches
//!    neither the AST the name came from nor the heap: it is a stack-buffer
//!    fold plus two interning hash lookups. An index lookup lands on the
//!    language server's per-keystroke path, so a key that allocated per call
//!    would be paid for on every character typed.
//!
//! Absence is a separate question from a miss. [`AnalysisContext::index`]
//! always holds a handle — [`NullIndex`] when no index was supplied — so
//! resolution code calls the index unconditionally and consults
//! [`AnalysisContext::index_loaded`] to decide what a miss *means*: with no
//! index attached a cross-file name stays
//! [`UnresolvedReason::External`](crate::UnresolvedReason::External) ("we did
//! not look"), and only a loaded index turns a miss into
//! [`AbsentFromWorkspace`](crate::UnresolvedReason::AbsentFromWorkspace).
//!
//! [`AnalysisContext::index`]: crate::AnalysisContext::index
//! [`AnalysisContext::index_loaded`]: crate::AnalysisContext::index_loaded

use std::sync::Arc;

use oxabl_ast::{AccessModifier, AstPools, StatementKind, StmtList, UsingSource};
use oxabl_lexer::oxabl_atom::OxablAtom;

use crate::builtin::{BuiltinTypeId, Catalog};
use crate::resolve::{CandidateAnswer, fold_atom, lookup_candidate};
use crate::{MemberParam, ResolvedType, Signature, SymbolKind};

// ---------------------------------------------------------------------------
// Keys
// ---------------------------------------------------------------------------

/// A name handed to the index: a qualified class name (`myapp.services.cache`),
/// a `RUN` target as written (`sub/thing.p`), a `SHARED` definition's name, or
/// a class member's name.
///
/// Case-folded on construction, because ABL is case-insensitive and every
/// other name in the symbol table is folded the same way. Dots, hyphens, and
/// path separators are preserved verbatim — the index, not this type, decides
/// how a qualified name maps onto a file.
///
/// **Both spellings are kept.** The folded one is the identity: `PartialEq`,
/// `Eq`, and `Hash` consider *only* it, so this stays a case-insensitive key
/// and two spellings of one ABL name are the same map entry. Equality
/// deliberately ignores [`as_written`](Self::as_written) — do not reach for
/// this type to tell two spellings apart.
///
/// The raw spelling is kept because a folded name cannot derive a file path on
/// a case-sensitive filesystem: `MyApp.Cache` lives in `MyApp/Cache.cls`, and
/// the folded `myapp/cache.cls` does not exist on Linux. Path derivation is
/// therefore [`as_written`](Self::as_written)'s job, with the folded spelling
/// only a fallback — see `oxabl_index::search`.
#[derive(Debug, Clone)]
pub struct IndexName {
    folded: OxablAtom,
    /// The spelling the source used. Interned rather than a `String` so `Clone`
    /// stays a refcount bump and this type keeps costing nothing to pass
    /// around on the language server's per-keystroke path.
    written: OxablAtom,
}

// Hand-written rather than derived: a derive would make the raw spelling part
// of the identity, and `MyApp.Cache` must remain the same key as `myapp.cache`
// everywhere this type is used as one. Written together so the `Hash`/`Eq`
// agreement is visible in one place.
impl PartialEq for IndexName {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.folded == other.folded
    }
}

impl Eq for IndexName {}

impl std::hash::Hash for IndexName {
    #[inline]
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.folded.hash(state);
    }
}

impl IndexName {
    /// Fold `raw`, and intern both spellings. Cheap enough for a per-reference
    /// call: the fold is a stack-buffer byte pass and interning a repeated name
    /// is a hash lookup, so carrying the raw spelling costs one extra lookup
    /// and no allocation.
    pub fn new(raw: &str) -> Self {
        IndexName {
            folded: fold_atom(raw),
            written: OxablAtom::from(raw),
        }
    }

    /// The **folded** name as a string — the identity, and what to install
    /// wherever a symbol-table name is expected.
    ///
    /// Must **not** be used to derive a file path: it has lost the source
    /// casing, so the path it yields misses on a case-sensitive filesystem.
    /// Use [`as_written`](Self::as_written) for that.
    #[inline]
    pub fn as_str(&self) -> &str {
        &self.folded
    }

    /// The folded name as an atom, ready to install as
    /// [`Symbol::name`](crate::Symbol::name) on a synthesized symbol.
    #[inline]
    pub fn as_atom(&self) -> &OxablAtom {
        &self.folded
    }

    /// The name **as the source spelled it**, casing intact. This is what a
    /// file path must be derived from; [`as_str`](Self::as_str) is the folded
    /// identity and is not interchangeable with it.
    #[inline]
    pub fn as_written(&self) -> &str {
        &self.written
    }

    /// The as-written spelling as an atom, for use as a *case-sensitive* map
    /// key. An `IndexName` cannot serve as one — its `Hash`/`Eq` ignore casing
    /// by design.
    #[inline]
    pub fn as_written_atom(&self) -> &OxablAtom {
        &self.written
    }
}

/// Identity of a file the index answered from.
///
/// Deliberately **not** [`FileId`](oxabl_common::FileId): that id space is
/// owned by the pipeline and anchors rendered diagnostics, and anchoring a
/// diagnostic at an indexed file would point it at a file the client never
/// loaded. This is an opaque handle in the *index's* id space — the
/// implementation that minted it is the one that can map it back to a path.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct IndexedFileId(u32);

impl IndexedFileId {
    /// Mint an id. Only an index implementation should call this; the values
    /// mean nothing outside the index that assigned them.
    #[inline]
    pub const fn new(value: u32) -> Self {
        IndexedFileId(value)
    }

    /// Stable integer for serialization and display. Do not fabricate.
    #[inline]
    pub const fn raw(self) -> u32 {
        self.0
    }
}

/// Generation counter for the whole index, mirroring
/// [`SchemaRevision`](oxabl_schema::SchemaRevision).
///
/// A [`Semantic`](crate::Semantic) is stamped with the revision it was
/// computed under, so a consumer holding results across an index rebuild can
/// tell they are stale. [`ABSENT`](Self::ABSENT) is reserved for
/// [`NullIndex`], which is what makes "analyzed with no index" distinguishable
/// from "analyzed against an index" in the output itself.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct IndexRevision(u32);

impl IndexRevision {
    /// The revision of [`NullIndex`] — no index was present.
    pub const ABSENT: IndexRevision = IndexRevision(0);

    /// Mint a revision. Only an index implementation should call this, and only
    /// with a monotonically increasing value.
    ///
    /// # Panics
    ///
    /// If `value` is `0`. That value is [`ABSENT`](Self::ABSENT), and this
    /// constructor is `pub` because out-of-crate implementors need it, so the
    /// reservation has to be enforced rather than merely documented: a real
    /// index that claimed `ABSENT` would read as *no index*, and
    /// [`AnalysisContext::index_loaded`](crate::AnalysisContext::index_loaded)
    /// is derived from exactly this value. Being a `const fn`, a literal `0` in
    /// a `const` initializer fails to compile rather than at run time.
    #[inline]
    pub const fn new(value: u32) -> Self {
        assert!(
            value != 0,
            "IndexRevision::new(0) is reserved for IndexRevision::ABSENT"
        );
        IndexRevision(value)
    }

    /// Stable integer for serialization and display. Do not fabricate.
    #[inline]
    pub const fn raw(self) -> u32 {
        self.0
    }
}

// ---------------------------------------------------------------------------
// Answers
// ---------------------------------------------------------------------------

/// The four states every index query can be in.
///
/// Total by construction: an implementation that cannot read a file, cannot
/// parse it, or cannot decide between two candidate files still returns one of
/// these. The split between the three negative states is the whole point, and
/// each one licenses a different thing to say to a user:
///
/// * `NotFound` is a fact about the *workspace* — searched, genuinely absent —
///   and a rule may report it.
/// * `Unusable` is a fact about *oxabl* — the file is right there and we could
///   not read or parse it — so no rule may blame the user for it.
/// * `Unknowable` is a fact about the *name* — statically undecidable, so no
///   amount of indexing would resolve it and no rule may report it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum IndexAnswer<T> {
    /// The index located the thing and this is it.
    Found(T),
    /// The index looked on the configured paths and it is genuinely absent.
    NotFound,
    /// A file that would supply the name **was located** and cannot be used *as a
    /// foreign file*: it is unreadable, its parse recovered errors, it does not
    /// visibly declare the name (a declaration spliced in from an `{include}`
    /// looks like this), or it is the very file being analysed.
    ///
    /// The last case is worth spelling out. An index excludes the analysed file
    /// from its own answers on purpose — the client analyses a buffer while the
    /// index answers from disk — so a program that `RUN`s itself finds nothing.
    /// That is not the file being absent; it is right there.
    ///
    /// Split out from [`Self::NotFound`], which folded it in while nothing
    /// branched on the difference. Once `undefined-symbol` began reporting an
    /// absent cross-file name, folding stopped being harmless: it would render
    /// "no such symbol" over a symbol whose declaration is sitting on disk, and
    /// blame the user for a gap in oxabl's own parser. A consumer that genuinely
    /// does not care may treat the two alike; the resolve pass does care, and
    /// maps this to `PresentButUnusable`.
    Unusable,
    /// The answer cannot be determined statically: a run-time-computed target,
    /// or two candidate files where exactly one match is required and picking
    /// the wrong link would be worse than declining.
    Unknowable,
}

impl<T> IndexAnswer<T> {
    /// Project the value inside a [`IndexAnswer::Found`], leaving the two
    /// negative states untouched — an implementation that answers a narrower
    /// question by deriving it from a wider one keeps the found/not-found/
    /// unknowable split instead of restating the match.
    pub fn map<U>(self, f: impl FnOnce(T) -> U) -> IndexAnswer<U> {
        match self {
            IndexAnswer::Found(value) => IndexAnswer::Found(f(value)),
            IndexAnswer::NotFound => IndexAnswer::NotFound,
            IndexAnswer::Unusable => IndexAnswer::Unusable,
            IndexAnswer::Unknowable => IndexAnswer::Unknowable,
        }
    }
}

/// Which name-to-path convention a [`WorkspaceIndex::located`] question uses.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LocateKind {
    /// A qualified class or interface name.
    Class,
    /// A literal `RUN` target.
    Program,
}

/// Where the file behind a name is, whatever its usability.
///
/// [`IndexAnswer::Unusable`] says a file was located and carries no identity,
/// because every other consumer of that answer only needs the verdict. A
/// dependency edge needs the file: a program oxabl cannot parse is still a file
/// the dependent unit depends on.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Located {
    /// No file was located, or the index cannot say which.
    Nowhere,
    /// The file is the one being analysed. Not a dependency on anything.
    Itself,
    /// The file the name maps onto.
    In(IndexedFileId),
}

/// Whether an indexed type was declared as a class, an interface or an enum.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ClassKind {
    Class,
    Interface,
    Enum,
}

/// The `USING` imports of one file, as the resolver reads them.
///
/// A type name means what the file that wrote it says it means. A consumer
/// walking from one file's class header to the next file's must therefore
/// resolve each parent name through the imports of the file that wrote it, not
/// its own; a [`ClassDescriptor`] carries this for that reason.
///
/// Spellings are kept as written, so two files whose imports differ only in
/// case are not equal and an incremental cache cannot serve one's file paths
/// for the other.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ImportContext {
    /// `USING <package>.<Name>`: the simple name folded, and the qualified name
    /// as written.
    types: Vec<(OxablAtom, String, UsingSource)>,
    /// `USING <package>.*`: each prefix keeps its trailing dot, so a candidate is
    /// `prefix + name`.
    packages: Vec<(String, UsingSource)>,
    /// Text the extraction did not read, such as an unexpanded `{include}`
    /// ahead of the header, may hold further imports.
    unseen: bool,
}

/// One spelling a bare or qualified type name may stand for: `prefix` then `name`, either of
/// which may be empty, made with no string and no atom. The resolve pass asks the scope tree and
/// the catalog with it as it is, and makes an [`IndexName`] only for a question to the index.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Spelling<'a> {
    prefix: &'a str,
    name: &'a str,
    /// The import names a .NET assembly, which no workspace file supplies.
    assembly: bool,
}

/// The bytes of a joined spelling that a stack buffer holds: every built-in type name and the
/// names of almost every workspace class. A longer one is joined in a string.
const SPELLING_INLINE: usize = 256;

impl<'a> Spelling<'a> {
    /// The spelling `name`, with no prefix.
    pub(crate) fn whole(name: &'a str) -> Self {
        Spelling {
            prefix: "",
            name,
            assembly: false,
        }
    }

    /// Whether the import names a .NET assembly.
    pub(crate) fn is_assembly(&self) -> bool {
        self.assembly
    }

    /// `f` of the text of the spelling: the name itself when there is no prefix, else the two
    /// joined in a buffer on the stack.
    pub(crate) fn with_text<R>(&self, f: impl FnOnce(&str) -> R) -> R {
        if self.prefix.is_empty() {
            return f(self.name);
        }
        let len = self.prefix.len() + self.name.len();
        if len > SPELLING_INLINE {
            return f(&format!("{}{}", self.prefix, self.name));
        }
        let mut buf = [0u8; SPELLING_INLINE];
        buf[..self.prefix.len()].copy_from_slice(self.prefix.as_bytes());
        buf[self.prefix.len()..len].copy_from_slice(self.name.as_bytes());
        // Two strings joined are a string.
        f(std::str::from_utf8(&buf[..len]).unwrap_or(""))
    }

    /// The spelling as an index key, with its atoms.
    pub(crate) fn index_name(&self) -> IndexName {
        self.with_text(IndexName::new)
    }

    /// [`Self::index_name`], or a clone of `known` when the spelling is its written text: the
    /// same name with no fold and no search of the atom set.
    pub(crate) fn index_name_or(&self, known: Option<&IndexName>) -> IndexName {
        match known {
            Some(known) if self.prefix.is_empty() && self.name == known.as_written() => {
                debug_assert_eq!(known.as_atom(), self.index_name().as_atom());
                known.clone()
            }
            _ => self.index_name(),
        }
    }

    /// The part of the spelling that its first segment is in: the prefix, else the name.
    fn head(&self) -> &'a str {
        if self.prefix.is_empty() {
            self.name
        } else {
            self.prefix
        }
    }

    /// Whether the spelling starts with the segment `root` and a dot, in any case.
    #[inline]
    fn starts_with_root(&self, root: &str) -> bool {
        let head = self.head().as_bytes();
        head.len() > root.len()
            && head[root.len()] == b'.'
            && head[..root.len()].eq_ignore_ascii_case(root.as_bytes())
    }

    /// Whether the spelling is in `Progress.*`, whose types the AVM supplies itself.
    pub(crate) fn is_progress(&self) -> bool {
        self.starts_with_root("Progress")
    }

    /// The built-in type of the shipped catalog that the spelling spells, read with no joined
    /// string ([`builtin_type_named`]).
    pub(crate) fn builtin_type(&self) -> Option<BuiltinTypeId> {
        if !BUILTIN_ROOTS.iter().any(|root| self.starts_with_root(root)) {
            return None;
        }
        // A prefix keeps the dot of its import; the catalog puts one between its two parts.
        let prefix = self.prefix.strip_suffix('.').unwrap_or(self.prefix);
        Catalog::shipped().type_named(prefix, self.name)
    }

    /// The spelling as the candidate of [`ImportContext::candidates`].
    fn candidate(self) -> ImportCandidate {
        if self.assembly {
            ImportCandidate::Assembly(self.index_name())
        } else {
            ImportCandidate::Name(self.index_name())
        }
    }
}

/// One spelling a bare or qualified type name may stand for.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum ImportCandidate {
    /// A qualified name to ask the index about.
    Name(IndexName),
    /// The import names a .NET assembly, which no workspace file supplies. The
    /// name is the qualified spelling, for a catalog of .NET types to look up.
    Assembly(IndexName),
}

impl ImportContext {
    /// No imports.
    pub const fn new() -> Self {
        ImportContext {
            types: Vec::new(),
            packages: Vec::new(),
            unseen: false,
        }
    }

    /// The imports `program` writes.
    ///
    /// Only top-level statements are read: ABL puts `USING` at file scope, ahead
    /// of the class or procedure body, and an import is legal nowhere else.
    pub fn from_statements(program: StmtList, pools: &AstPools) -> Self {
        let mut imports = Self::new();
        for stmt in pools.stmt_iter(program) {
            let StatementKind::Using {
                type_name, source, ..
            } = &stmt.kind
            else {
                continue;
            };
            match type_name.strip_suffix('*') {
                // `USING MyApp.Services.*` names no single class: it widens the
                // set of prefixes an unqualified name is tried against.
                Some(prefix) => imports.packages.push((prefix.to_string(), *source)),
                // `USING MyApp.Services.Cache` makes `Cache` mean this one name,
                // stored under the spelling a later reference will use.
                None => {
                    let simple = type_name.rsplit('.').next().unwrap_or(type_name);
                    imports
                        .types
                        .push((fold_atom(simple), type_name.clone(), *source));
                }
            }
        }
        imports
    }

    /// Mark that the file may import more than was read.
    pub fn with_unseen_imports(mut self) -> Self {
        self.unseen = true;
        self
    }

    /// Whether the file imports nothing that was read.
    pub fn is_empty(&self) -> bool {
        self.types.is_empty() && self.packages.is_empty()
    }

    /// Whether the file may import more than was read.
    pub fn has_unseen_imports(&self) -> bool {
        self.unseen
    }

    /// Whether the file writes any `USING ... FROM ASSEMBLY` statement.
    pub fn has_assembly_import(&self) -> bool {
        self.types
            .iter()
            .any(|(_, _, source)| *source == UsingSource::Assembly)
            || self
                .packages
                .iter()
                .any(|(_, source)| *source == UsingSource::Assembly)
    }

    /// The qualified name an explicit import maps the bare name `raw` to, first
    /// import first.
    pub(crate) fn explicit(&self, raw: &str) -> Option<IndexName> {
        if raw.contains('.') {
            return None;
        }
        let simple = fold_atom(raw);
        self.types
            .iter()
            .find(|(name, ..)| *name == simple)
            .map(|(_, qualified, _)| IndexName::new(qualified))
    }

    /// The qualified name an explicit import maps the bare name `raw` to, first import first,
    /// as [`Self::explicit`] with no atom made.
    pub(crate) fn explicit_qualified<'a>(&'a self, raw: &'a str) -> Option<&'a str> {
        if raw.contains('.') {
            return None;
        }
        self.explicit_imports(raw)
            .next()
            .map(|(_, qualified, _)| qualified.as_str())
    }

    /// Every explicit import that maps the bare name `raw`, as qualified names.
    pub(crate) fn explicit_all(&self, raw: &str) -> impl Iterator<Item = &str> {
        let simple = fold_atom(raw);
        self.types
            .iter()
            .filter(move |(name, ..)| *name == simple)
            .map(|(_, qualified, _)| qualified.as_str())
    }

    /// The wildcard prefixes, each with its trailing dot.
    pub(crate) fn prefixes(&self) -> impl Iterator<Item = &str> {
        self.packages.iter().map(|(prefix, _)| prefix.as_str())
    }

    /// The type of the catalog of .NET types that the name `raw`, written in the
    /// file these imports belong to, stands for: the first spelling that
    /// [`Self::candidates`] gives which the catalog holds. For a consumer with
    /// no analysed file, such as the completion of members after a type name.
    pub fn dotnet_type(
        &self,
        catalog: &oxabl_dotnet::DotnetCatalog,
        raw: &str,
    ) -> Option<oxabl_dotnet::DotnetTypeId> {
        self.candidates(raw).find_map(|candidate| match candidate {
            ImportCandidate::Name(name) | ImportCandidate::Assembly(name) => {
                catalog.find_type_id(name.as_written())
            }
        })
    }

    /// The `Progress.Lang` class the implicit import supplies for the bare name
    /// `raw`, qualified. `None` for a dotted name, for a name that is no
    /// `Progress.Lang` class, and for one an explicit import maps to another
    /// class — that import is the name's meaning.
    pub(crate) fn implicit_lang_class(&self, raw: &str) -> Option<IndexName> {
        self.implicit_lang_spelling(raw, raw.contains('.'))
            .map(|spelling| spelling.index_name())
    }

    /// [`Self::implicit_lang_class`] as a spelling, with no atom made. `dotted` says whether
    /// `raw` holds a dot.
    fn implicit_lang_spelling<'a>(&self, raw: &'a str, dotted: bool) -> Option<Spelling<'a>> {
        debug_assert_eq!(dotted, raw.contains('.'));
        if dotted || !is_implicit_lang_name(raw) || self.explicit_imports(raw).next().is_some() {
            return None;
        }
        Some(Spelling {
            prefix: IMPLICIT_LANG_PREFIX,
            name: raw,
            assembly: false,
        })
    }

    /// The explicit imports whose simple name is `raw`, in any case, first import first.
    fn explicit_imports<'a>(
        &'a self,
        raw: &'a str,
    ) -> impl Iterator<Item = &'a (OxablAtom, String, UsingSource)> + 'a {
        self.types
            .iter()
            .filter(move |(name, ..)| name.as_str().eq_ignore_ascii_case(raw))
    }

    /// The spellings `raw` may stand for, in the order the AVM tries them:
    ///
    /// 1. A dotted name as a qualified name.
    /// 2. Each explicit `USING <package>.<Name>` whose simple name matches.
    /// 3. Each wildcard prefix, as `prefix + raw`.
    /// 4. An undotted name as a qualified name, last of the file's own because it
    ///    is far more often an import than a class in the unnamed package.
    /// 5. The `Progress.Lang` class the implicit import supplies, which ranks
    ///    below every import the file writes.
    ///
    /// An import from an assembly stands for no workspace file; it ends the
    /// useful part of the sequence.
    pub(crate) fn candidates<'a>(
        &'a self,
        raw: &'a str,
    ) -> impl Iterator<Item = ImportCandidate> + 'a {
        self.spellings(raw).map(Spelling::candidate)
    }

    /// [`Self::candidates`] as spellings, in the same order, with no string and no atom made.
    pub(crate) fn spellings<'a>(&'a self, raw: &'a str) -> impl Iterator<Item = Spelling<'a>> + 'a {
        self.spellings_of(raw, raw.contains('.'))
    }

    /// [`Self::spellings`] of a name that holds a dot when `dotted` is true.
    pub(crate) fn spellings_of<'a>(
        &'a self,
        raw: &'a str,
        dotted: bool,
    ) -> impl Iterator<Item = Spelling<'a>> + 'a {
        debug_assert_eq!(dotted, raw.contains('.'));
        let assembly = |source: &UsingSource| *source == UsingSource::Assembly;
        dotted
            .then(|| Spelling::whole(raw))
            .into_iter()
            .chain(
                self.explicit_imports(raw)
                    .map(move |(_, name, source)| Spelling {
                        prefix: "",
                        name,
                        assembly: assembly(source),
                    }),
            )
            .chain(self.packages.iter().map(move |(prefix, source)| Spelling {
                prefix,
                name: raw,
                assembly: assembly(source),
            }))
            .chain((!dotted).then(|| Spelling::whole(raw)))
            .chain(self.implicit_lang_spelling(raw, dotted))
    }
}

/// What a type name written in a class header stands for, found with the
/// search order the resolve pass uses (see [`ImportContext::resolve_class`]).
#[derive(Debug, Clone)]
pub enum ClassResolution {
    /// A class or interface of the workspace.
    Class(Arc<ClassDescriptor>),
    /// A documented built-in type. The AVM supplies it, so no workspace file
    /// holds it. The id is that of [`Catalog::shipped`](crate::builtin::Catalog::shipped).
    Builtin(BuiltinTypeId),
    /// An import from a .NET assembly, which oxabl does not read.
    Assembly,
    /// An index is attached and no candidate spelling matched a class.
    NotFound,
    /// A file that would declare the class was located and could not be used.
    Unusable,
    /// The index declined to choose between candidate files.
    Unknowable,
}

impl ImportContext {
    /// Resolve the type name `raw`, written in the file these imports belong
    /// to, through `index`: the dotted name, the explicit imports, the
    /// wildcard prefixes, the bare name, then the implicit `Progress.Lang`
    /// import. The order of one candidate is that of the resolve pass
    /// (`lookup_candidate`): a `Progress.*` built-in type first, whatever the
    /// workspace holds; for an `OpenEdge.*` or `Ccs.*` name, a workspace class
    /// wins over the built-in type of the same name.
    ///
    /// This is the lookup of `search_in_imports` in the resolve pass, without
    /// the scope tree and without minting a symbol, for a consumer that has a
    /// class header and no analysed file.
    pub fn resolve_class(&self, raw: &str, index: &dyn WorkspaceIndex) -> ClassResolution {
        for candidate in self.candidates(raw) {
            let ImportCandidate::Name(name) = candidate else {
                return ClassResolution::Assembly;
            };
            let asked = lookup_candidate(&name, || match index.class(&name) {
                IndexAnswer::NotFound => None,
                answer => Some(answer),
            });
            match asked {
                CandidateAnswer::Builtin(class) => return ClassResolution::Builtin(class),
                CandidateAnswer::Index(IndexAnswer::Found(descriptor)) => {
                    return ClassResolution::Class(descriptor);
                }
                CandidateAnswer::Index(IndexAnswer::Unusable) => {
                    return ClassResolution::Unusable;
                }
                CandidateAnswer::Index(IndexAnswer::Unknowable) => {
                    return ClassResolution::Unknowable;
                }
                CandidateAnswer::Index(IndexAnswer::NotFound) | CandidateAnswer::Next => {}
            }
        }
        ClassResolution::NotFound
    }

    /// Whether the simple name `raw` can stand, under these imports, for a
    /// type other than the workspace class `own`: another class of the
    /// workspace, a built-in type or a type of an assembly, at any place of
    /// the search order.
    pub fn reaches_other_type(&self, raw: &str, own: &str, index: &dyn WorkspaceIndex) -> bool {
        self.candidates(raw).any(|candidate| match candidate {
            ImportCandidate::Assembly(_) => true,
            ImportCandidate::Name(name) => {
                !name.as_written().eq_ignore_ascii_case(own)
                    && (builtin_type_named(name.as_written()).is_some()
                        || !matches!(index.class(&name), IndexAnswer::NotFound))
            }
        })
    }

    /// The documented built-in type that the type name `raw` stands for, in
    /// the search order of the resolve pass (the implicit `Progress.Lang`
    /// import last). `None` when no candidate is a built-in type.
    pub fn builtin_type(&self, raw: &str) -> Option<BuiltinTypeId> {
        self.candidates(raw).find_map(|candidate| match candidate {
            ImportCandidate::Name(name) => builtin_type_named(name.as_written()),
            ImportCandidate::Assembly(_) => None,
        })
    }
}

/// The first segment of every built-in type name. A name with another first segment, or with
/// none, is no built-in type, and the answer needs no read of the catalog: the first read
/// checks the whole blob, and a file that names no built-in type must not pay for it. The test
/// `the_roots_name_every_built_in_type` keeps this list equal to the catalog.
const BUILTIN_ROOTS: [&str; 3] = ["Progress", "OpenEdge", "Ccs"];

/// The prefix of the implicit `USING Progress.Lang.*`.
const IMPLICIT_LANG_PREFIX: &str = "Progress.Lang.";

/// Whether `raw`, in any case, is the simple name of a `Progress.Lang` class that the implicit
/// import supplies ([`crate::resolve::is_implicit_lang_class`]), folded on the stack.
fn is_implicit_lang_name(raw: &str) -> bool {
    const LONGEST: usize = 32;
    if raw.len() > LONGEST {
        return false;
    }
    let mut buf = [0u8; LONGEST];
    for (at, byte) in raw.bytes().enumerate() {
        buf[at] = byte.to_ascii_lowercase();
    }
    std::str::from_utf8(&buf[..raw.len()]).is_ok_and(crate::resolve::is_implicit_lang_class)
}

/// The type of the shipped catalog that `name` spells, in any case and with
/// generic arguments left out.
pub(crate) fn builtin_type_named(name: &str) -> Option<BuiltinTypeId> {
    let (root, _) = name.split_once('.')?;
    if !BUILTIN_ROOTS
        .iter()
        .any(|known| known.eq_ignore_ascii_case(root))
    {
        return None;
    }
    Catalog::shipped().type_named("", name)
}

/// What the index knows about one class or interface, *before* any chain
/// walking.
///
/// `inherits` and `implements` are the names **as the declaring file wrote
/// them**, unresolved. Resolving them is the consumer's job on purpose: the
/// consumer is the one that must record an unresolved parent against the
/// child's symbol, and keeping the walk out of the index is what preserves
/// per-class early cutoff — an answer that had already followed the chain
/// would have to be invalidated whenever any ancestor changed.
///
/// A written name is only meaningful beside the imports of the file that wrote
/// it, so `imports` travels with it. Resolve a parent through those, never
/// through the imports of the file that asked.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClassDescriptor {
    /// The class as indexed — the folded qualified name.
    pub name: IndexName,
    /// The file that declares it.
    pub file: IndexedFileId,
    pub kind: ClassKind,
    /// The `INHERITS` name as written, if any. `None` distinguishes "declares
    /// no parent" from a parent that failed to resolve.
    pub inherits: Option<IndexName>,
    /// The `IMPLEMENTS` names as written, in declaration order.
    pub implements: Vec<IndexName>,
    /// The `USING` imports of the declaring file, which `inherits`,
    /// `implements` and class-typed members and parameters are written under.
    /// Empty when the class names no supertype and no class-typed member.
    pub imports: Arc<ImportContext>,
    /// Whether the member list is whole, each member with its own name. `false`
    /// when the class body holds an `{include}` the index could not read, an
    /// `&IF` around a member declaration, or a preprocessor reference outside
    /// every member declaration or in a member name: another compile may
    /// declare more members, or name one differently.
    pub members_complete: bool,
    /// Names that the class body declares and that are no member: those of its
    /// queries, streams, frames and widgets.
    pub other_names: Vec<IndexName>,
    /// Whether the header says `ABSTRACT`. An abstract class need not declare
    /// the methods of its interfaces.
    pub is_abstract: bool,
}

/// A [`ResolvedType`] proven safe to carry across a file boundary.
///
/// A bare [`ResolvedType`] is not: its `Class`, `Buffer`, and `Table` variants
/// carry a [`SymbolId`](crate::SymbolId) or a
/// [`TableId`](oxabl_schema::TableId) valid only in the tables of the file that
/// minted it, so handing one across the seam would produce a dangling
/// reference in the consumer's symbol table.
///
/// The field is private — as with [`IndexName`] — so [`PortableType::new`] is
/// the *only* way an out-of-crate index implementation can produce one. A
/// public payload would let an implementor write the file-scoped type straight
/// into the variant and smuggle the dangling id across the seam the check
/// exists to guard.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PortableType(ResolvedType);

impl PortableType {
    /// Check `ty` for file-scoped ids and wrap it if it has none.
    ///
    /// Returns `None` for `Class`, `Buffer`, and `Table` (and arrays over
    /// them) — use [`MemberType::Named`] for those. Extraction code should
    /// treat a `None` here as "spell this one as a name", never as a reason to
    /// drop the member.
    pub fn new(ty: ResolvedType) -> Option<Self> {
        fn is_portable(ty: &ResolvedType) -> bool {
            match ty {
                ResolvedType::Primitive(_) | ResolvedType::Unknown | ResolvedType::Error => true,
                ResolvedType::Array { element, .. } => is_portable(element),
                ResolvedType::Class(_) | ResolvedType::Buffer(_) | ResolvedType::Table(..) => false,
            }
        }
        is_portable(&ty).then_some(PortableType(ty))
    }

    /// The wrapped type, ready to install on a synthesized symbol.
    #[inline]
    pub fn as_resolved(&self) -> &ResolvedType {
        &self.0
    }
}

/// Declared type of an indexed member, in a form that survives crossing a file
/// boundary.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MemberType {
    /// A type whose meaning does not depend on any one file's side tables — a
    /// primitive, an array over one, `Unknown`, or `Error`. Install directly
    /// on a synthesized symbol.
    Portable(PortableType),
    /// A class- or interface-typed declaration, carried as the name written in
    /// the declaring file. The consumer resolves it in *its own* symbol space,
    /// through [`WorkspaceIndex::class`] if need be.
    Named(IndexName),
    /// The declaration carries no type: a `VOID` method, or a form that names
    /// none.
    Untyped,
}

impl MemberType {
    /// Wrap a [`ResolvedType`] that is safe to carry across files, deferring to
    /// [`PortableType::new`] for the check — the one construction path.
    pub fn portable(ty: ResolvedType) -> Option<Self> {
        PortableType::new(ty).map(MemberType::Portable)
    }
}

/// One member the index reports for a class: enough to synthesize a symbol for
/// it in the consuming file without reading the declaring file again.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemberDescriptor {
    /// Folded member name.
    pub name: IndexName,
    /// The symbol kind to synthesize. Methods are
    /// [`SymbolKind::Function`] — the same kind the declare pass gives a
    /// method declared locally — and properties are [`SymbolKind::Property`].
    /// Class-level data members carry the kind the declare pass gives them:
    /// variable, buffer, temp-table, dataset, data-source or event.
    pub kind: SymbolKind,
    /// Declared return type for a method, value type for a property.
    pub ty: MemberType,
    /// Declared accessibility, as the AST spells it. An undecorated member is
    /// `Public`, matching ABL's default.
    pub access: AccessModifier,
    /// `STATIC` members are reached through the type name rather than an
    /// instance, so the consumer needs to tell them apart from instance
    /// members.
    pub is_static: bool,
    /// An `ABSTRACT` method, property or event, which a subclass implements.
    pub is_abstract: bool,
    /// A `FINAL` method, which no subclass overrides.
    pub is_final: bool,
    /// The table a buffer member is `FOR`; `None` for every other member.
    pub record: Option<MemberRecord>,
    /// The parameter list of a method. `None` for every other member, and
    /// for a method whose list an `&IF` or an `{include}` hides.
    pub params: Option<Arc<[MemberParam]>>,
}

/// The members a class declares itself: the flat surface of one class file, built once by the
/// index for each revision of the file and shared by every file that reads the class.
///
/// The rows are in declaration order, and [`Self::named`] finds the rows of a folded name with a
/// binary search of the hashes of the names, so a reader looks a member up in place and copies
/// nothing. Derefs to the rows.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ClassMembers {
    rows: Box<[MemberDescriptor]>,
    /// The hash of the folded name of each row ([`name_hash`]) and the place of the row, sorted:
    /// the rows of a name are one run, in declaration order (a run may hold the rows of another
    /// name of the same hash).
    by_name: Box<[(u32, u32)]>,
}

/// The hash of a folded member name that [`ClassMembers`] sorts its rows by: FNV-1a, 32 bits.
#[inline]
pub fn name_hash(folded: &str) -> u32 {
    let mut hash: u32 = 0x811c_9dc5;
    for &byte in folded.as_bytes() {
        hash = (hash ^ u32::from(byte)).wrapping_mul(0x0100_0193);
    }
    hash
}

impl ClassMembers {
    /// The members `rows`, in declaration order.
    pub fn new(rows: Vec<MemberDescriptor>) -> Self {
        let count = u32::try_from(rows.len());
        assert!(count.is_ok(), "a class has fewer than 2^32 members");
        let mut by_name: Vec<(u32, u32)> = (0..count.unwrap_or(0))
            .zip(&rows)
            .map(|(at, row)| (name_hash(row.name.as_str()), at))
            .collect();
        by_name.sort_unstable();
        assert_eq!(by_name.len(), rows.len());
        Self {
            rows: rows.into_boxed_slice(),
            by_name: by_name.into_boxed_slice(),
        }
    }

    /// The members `rows`, shared.
    pub fn shared(rows: Vec<MemberDescriptor>) -> Arc<Self> {
        Arc::new(Self::new(rows))
    }

    /// The rows of the folded name `folded`, in declaration order.
    pub fn named<'a>(&'a self, folded: &'a str) -> impl Iterator<Item = &'a MemberDescriptor> {
        self.named_hashed(folded, name_hash(folded))
            .map(|(_, row)| row)
    }

    /// [`Self::named`] with the place of each row, with the [`name_hash`] of `folded` given.
    pub fn named_hashed<'a>(
        &'a self,
        folded: &'a str,
        hash: u32,
    ) -> impl Iterator<Item = (u32, &'a MemberDescriptor)> {
        debug_assert_eq!(hash, name_hash(folded));
        let first = self.by_name.partition_point(|&(h, _)| h < hash);
        self.by_name[first..]
            .iter()
            .take_while(move |&&(h, _)| h == hash)
            .map(|&(_, at)| (at, &self.rows[at as usize]))
            .filter(move |(_, row)| row.name.as_str() == folded)
    }
}

impl std::ops::Deref for ClassMembers {
    type Target = [MemberDescriptor];

    fn deref(&self) -> &[MemberDescriptor] {
        &self.rows
    }
}

impl FromIterator<MemberDescriptor> for ClassMembers {
    fn from_iter<I: IntoIterator<Item = MemberDescriptor>>(rows: I) -> Self {
        Self::new(rows.into_iter().collect())
    }
}

/// The table a buffer member reads, as the declaring file wrote it.
///
/// The consumer decides what the name means in its own scope: an inherited
/// temp-table of that name wins over a schema table, as it does in the
/// declaring file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemberRecord {
    /// The table name, with its database qualifier if written.
    pub table: IndexName,
    /// The declaration said `FOR TEMP-TABLE`: the name is never a schema table.
    pub temp_table: bool,
}

impl MemberDescriptor {
    /// Whether a subclass in another file inherits this member.
    ///
    /// `PackagePrivate` answers `false`: ABL scopes it to the declaring
    /// package, and the index does not model packages, so the conservative
    /// answer avoids synthesizing a member a later access-check rule would
    /// have to report as a violation on an already-resolved reference.
    /// `PackageProtected` also reaches subclasses, so it answers `true`.
    #[inline]
    pub fn inherited_by_subclass(&self) -> bool {
        matches!(
            self.access,
            AccessModifier::Public | AccessModifier::Protected | AccessModifier::PackageProtected
        )
    }
}

// ---------------------------------------------------------------------------
// The trait
// ---------------------------------------------------------------------------

/// The four questions the semantic layer may ask about another file.
///
/// Object-safe, and deliberately **not** `Send + Sync`. That bound would read as
/// harmless prudence and would in fact rule out the incremental implementation
/// this seam exists to serve: a salsa-backed index answers by calling tracked
/// queries, so it must hold a borrow of the database handle, and salsa makes a
/// database `Send` but **not** `Sync` on purpose — a handle belongs to one
/// thread, and each worker gets its own snapshot clone. A `Send + Sync` trait
/// object could therefore never be implemented over a snapshot.
///
/// Nothing is lost by dropping it. Sharing is required of the *handles that are
/// actually shared* — the language server keeps its `Arc`-shaped index handle
/// (KTD8) in its cloned configuration and builds the borrowing `&dyn` view
/// inside the query that uses it — and an implementation that genuinely is
/// shareable across threads still is: `oxabl_index::BatchIndex` pins its own
/// `Send + Sync` in a test.
///
/// There are exactly four queries and no client carve-outs, plus the follow-up
/// [`Self::located`] a consumer asks after an `Unusable` answer. A client that
/// cannot answer one of them answers [`IndexAnswer::NotFound`] for it — it
/// does not get a narrower trait.
///
/// Every query is total in the sense of property 1 above: three answers, no
/// error variant. That is not a mandate to swallow unwinding — an
/// implementation must never turn a salsa `Cancelled` (which travels as a panic
/// payload) into `NotFound`; cancellation propagates, as it does through the
/// unguarded `LintPipeline::expand`/`collect` in `oxabl_pipeline/src/lint.rs`.
pub trait WorkspaceIndex {
    /// Look up a class or interface by qualified name.
    ///
    /// The returned descriptor is `Arc`-wrapped so a memoizing implementation
    /// hands back a refcount bump rather than a deep clone on every reference
    /// to the same type.
    fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>>;

    /// List the members `class` **declares itself**, in declaration order.
    ///
    /// Inherited members are deliberately not included: the consumer walks the
    /// chain with [`ClassDescriptor::inherits`] and calls this once per level.
    /// Folding ancestors in here would make every answer depend on every
    /// ancestor's file and destroy the per-class early cutoff this query set
    /// exists to provide.
    ///
    /// `NotFound` for a name that is not a class at all — the same answer
    /// [`Self::class`] gives, so a consumer need not special-case the pair.
    fn class_members(&self, class: &IndexName) -> IndexAnswer<Arc<ClassMembers>>;

    /// Look up the program a literal `RUN` target names, returning the file
    /// that supplies it.
    ///
    /// `Unknowable` when more than one file on the search paths matches:
    /// linking to the wrong program is worse than declining to link.
    fn program(&self, target: &IndexName) -> IndexAnswer<IndexedFileId>;

    /// Look up the file whose `DEFINE NEW [GLOBAL] SHARED` definition produces
    /// `name`, for a consumer's `DEFINE SHARED` to link against.
    fn shared_producer(&self, name: &IndexName) -> IndexAnswer<IndexedFileId>;

    /// The file `name` maps onto, even when [`Self::class`] or [`Self::program`]
    /// answered [`IndexAnswer::Unusable`] for it.
    ///
    /// Asked only after such an answer, so an implementation may search again
    /// rather than memoize. Defaults to [`Located::Nowhere`], which costs a
    /// consumer the edge and nothing else: the unresolved row is still recorded.
    fn located(&self, _kind: LocateKind, _name: &IndexName) -> Located {
        Located::Nowhere
    }

    /// The parameters of the program a literal `RUN` names, or of one of its
    /// internal procedures when `procedure` is given.
    ///
    /// `None` when the index cannot say: no such program, a file it cannot
    /// use, a parameter list its statements do not show whole, a procedure
    /// the file does not define with a body. A consumer must treat `None` as
    /// Unknown, never as "takes no parameters". Defaults to `None`.
    fn signature(
        &self,
        _program: &IndexName,
        _procedure: Option<&IndexName>,
    ) -> Option<Arc<Signature>> {
        None
    }

    /// Whether some file of the run's workspace defines an internal procedure
    /// called `name`: a procedure that a super procedure or a persistent
    /// procedure may supply to a plain `RUN name`.
    ///
    /// `None` when the index holds no list of the workspace's files, so it
    /// cannot say. Defaults to `None`.
    fn workspace_defines_procedure(&self, _name: &IndexName) -> Option<bool> {
        None
    }

    /// A point where a long analysis may stop, because nobody waits for its
    /// answer any more. An incremental implementation unwinds here with its
    /// cancellation, as it does inside a query it answers. The analysis calls
    /// this once for each statement it walks and each lint rule it runs, so
    /// an implementation must make it cheap. Defaults to doing nothing.
    fn checkpoint(&self) {}

    /// The generation this index is on. Stamped onto every
    /// [`Semantic`](crate::Semantic) so stale results are detectable.
    /// Implementations must not return [`IndexRevision::ABSENT`] — that value
    /// means [`NullIndex`].
    fn revision(&self) -> IndexRevision;

    /// Whether this index has anywhere at all to search.
    ///
    /// An index configured with no search paths answers `NotFound` to every
    /// name, which is indistinguishable from having searched and found nothing —
    /// and reporting a name as absent from the workspace on that basis would be
    /// a claim nothing was ever in a position to make. The resolve pass reads
    /// this once, through
    /// [`AnalysisContext::index_searches_paths`](crate::AnalysisContext::index_searches_paths),
    /// and files such a miss as [`UnresolvedReason::External`](crate::UnresolvedReason::External)
    /// instead: "we did not look" is the truthful answer when there was nowhere
    /// to look. It also keeps the browser — which has no filesystem — from
    /// diverging from the CLI.
    ///
    /// Defaults to `true`, so an implementation that always has somewhere to
    /// look says nothing. `false` does **not** mean the index is absent: a
    /// seeded file list can still answer `shared_producer` with no path
    /// configured, which is why this is a separate question from
    /// [`Self::revision`].
    fn searches_any_path(&self) -> bool {
        true
    }

    /// The catalog of .NET types the run reads, when the project configured
    /// one. [`AnalysisContext::with_index`](crate::AnalysisContext::with_index)
    /// takes it from here, so every client that hands an index to an analysis
    /// hands the catalog too, with no second parameter on each call between.
    /// Defaults to `None`: no .NET type is known, and none is judged.
    fn dotnet(&self) -> Option<&oxabl_dotnet::DotnetCatalog> {
        None
    }
}

/// The index that knows nothing.
///
/// Answers `NotFound` to every query so resolution code can call the index
/// without a branch; the branch that matters is
/// [`AnalysisContext::index_loaded`](crate::AnalysisContext::index_loaded),
/// which is `false` whenever this is the handle and keeps every cross-file
/// miss on today's `External` path.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct NullIndex;

impl WorkspaceIndex for NullIndex {
    fn class(&self, _name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>> {
        IndexAnswer::NotFound
    }

    fn class_members(&self, _class: &IndexName) -> IndexAnswer<Arc<ClassMembers>> {
        IndexAnswer::NotFound
    }

    fn program(&self, _target: &IndexName) -> IndexAnswer<IndexedFileId> {
        IndexAnswer::NotFound
    }

    fn shared_producer(&self, _name: &IndexName) -> IndexAnswer<IndexedFileId> {
        IndexAnswer::NotFound
    }

    fn revision(&self) -> IndexRevision {
        IndexRevision::ABSENT
    }

    /// Nowhere to look, which is the whole nature of this index.
    fn searches_any_path(&self) -> bool {
        false
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::PrimitiveTy;

    #[test]
    fn index_name_folds_case_and_keeps_qualification() {
        let a = IndexName::new("MyApp.Services.Cache");
        let b = IndexName::new("myapp.services.CACHE");
        assert_eq!(a, b);
        assert_eq!(a.as_str(), "myapp.services.cache");
        assert_eq!(a.as_atom(), b.as_atom());
    }

    #[test]
    fn index_name_equality_ignores_case_while_the_raw_spelling_survives() {
        use std::hash::{BuildHasher, RandomState};

        let written = IndexName::new("MyApp.Cache");
        let folded = IndexName::new("myapp.cache");

        // Identity is the folded spelling: same key, same hash. Every map keyed
        // by `IndexName` depends on this.
        assert_eq!(written, folded);
        let hasher = RandomState::new();
        assert_eq!(hasher.hash_one(&written), hasher.hash_one(&folded));
        assert_eq!(written.as_str(), folded.as_str());

        // The raw spelling is still there for path derivation, and it is *not*
        // part of the identity — the two lines above are the reason a
        // case-sensitive cache key has to be `as_written_atom`, not the name.
        assert_eq!(written.as_written(), "MyApp.Cache");
        assert_eq!(folded.as_written(), "myapp.cache");
        assert_ne!(written.as_written(), folded.as_written());
        assert_ne!(written.as_written_atom(), folded.as_written_atom());
    }

    #[test]
    fn index_name_folds_names_longer_than_the_stack_buffer() {
        let long = "A".repeat(200);
        assert_eq!(IndexName::new(&long).as_str(), "a".repeat(200));
    }

    #[test]
    fn null_index_answers_not_found_for_every_query() {
        let idx = NullIndex;
        let name = IndexName::new("myapp.foo");
        assert_eq!(idx.class(&name), IndexAnswer::NotFound);
        assert_eq!(idx.class_members(&name), IndexAnswer::NotFound);
        assert_eq!(
            idx.program(&IndexName::new("thing.p")),
            IndexAnswer::NotFound
        );
        assert_eq!(idx.shared_producer(&name), IndexAnswer::NotFound);
    }

    #[test]
    fn null_index_revision_is_absent() {
        assert_eq!(NullIndex.revision(), IndexRevision::ABSENT);
        assert_eq!(IndexRevision::ABSENT.raw(), 0);
    }

    #[test]
    fn null_index_is_usable_through_a_shared_handle() {
        // KTD8: the language server holds `Arc<dyn WorkspaceIndex>` and
        // borrows it into the `&dyn` slot. Assert that coercion compiles.
        let shared: Arc<dyn WorkspaceIndex> = Arc::new(NullIndex);
        let borrowed: &dyn WorkspaceIndex = &*shared;
        assert_eq!(borrowed.revision(), IndexRevision::ABSENT);
    }

    #[test]
    #[should_panic(expected = "reserved for IndexRevision::ABSENT")]
    fn minting_the_absent_revision_is_rejected() {
        // `new` is `pub` for out-of-crate implementors, so the reservation of 0
        // has to be enforced rather than documented. `black_box` keeps the
        // argument out of a const context, where this is a compile error
        // instead of a run-time panic.
        let _ = IndexRevision::new(std::hint::black_box(0));
    }

    #[test]
    fn portable_accepts_file_independent_types() {
        assert_eq!(
            MemberType::portable(ResolvedType::Primitive(PrimitiveTy::Integer)),
            Some(MemberType::Portable(
                PortableType::new(ResolvedType::Primitive(PrimitiveTy::Integer)).unwrap()
            ))
        );
        assert!(MemberType::portable(ResolvedType::Unknown).is_some());
        let array = ResolvedType::Array {
            element: Box::new(ResolvedType::Primitive(PrimitiveTy::Character)),
            extent: Some(4),
        };
        let wrapped = PortableType::new(array.clone()).expect("array over a primitive is portable");
        // The wrapper is transparent: the consumer gets back exactly the type
        // the index extracted, ready to install on a synthesized symbol.
        assert_eq!(wrapped.as_resolved(), &array);
        assert!(MemberType::portable(array).is_some());
    }

    #[test]
    fn portable_rejects_types_carrying_single_file_ids() {
        use crate::SymbolId;
        // The guard lives on `PortableType::new`, which is the only way to
        // construct the variant's payload, so rejecting here rejects everywhere.
        assert!(PortableType::new(ResolvedType::Class(SymbolId::new(0))).is_none());
        assert!(MemberType::portable(ResolvedType::Class(SymbolId::new(0))).is_none());
        assert!(MemberType::portable(ResolvedType::Buffer(SymbolId::new(0))).is_none());
        assert!(
            MemberType::portable(ResolvedType::Array {
                element: Box::new(ResolvedType::Class(SymbolId::new(0))),
                extent: None,
            })
            .is_none()
        );
    }

    #[test]
    fn the_rows_of_a_name_are_found_in_declaration_order_and_no_other() {
        let member = |name: &str, kind| MemberDescriptor {
            name: IndexName::new(name),
            params: None,
            kind,
            ty: MemberType::Untyped,
            access: AccessModifier::Public,
            is_static: false,
            is_abstract: false,
            is_final: false,
            record: None,
        };
        // Many names, so that the order of the hashes is not the order of the rows, and each
        // name twice, as an overload is.
        let mut rows = Vec::new();
        for n in 0..600 {
            rows.push(member(&format!("Name{n}"), SymbolKind::Function));
            rows.push(member(&format!("name{}", 599 - n), SymbolKind::Property));
        }
        let members = ClassMembers::new(rows.clone());
        assert_eq!(members.len(), rows.len());
        for n in [0, 1, 299, 598, 599] {
            let folded = format!("name{n}");
            let found: Vec<&MemberDescriptor> = members.named(&folded).collect();
            let expected: Vec<&MemberDescriptor> = rows
                .iter()
                .filter(|row| row.name.as_str() == folded)
                .collect();
            assert_eq!(found.len(), 2, "{folded}");
            assert_eq!(found, expected, "{folded}");
        }
        assert_eq!(members.named("name600").count(), 0);
        assert_eq!(members.named("").count(), 0);
    }

    #[test]
    fn private_and_package_private_members_are_not_inherited() {
        let member = |access| MemberDescriptor {
            name: IndexName::new("calculate-total"),
            params: None,
            kind: SymbolKind::Function,
            ty: MemberType::Untyped,
            access,
            is_static: false,
            is_abstract: false,
            is_final: false,
            record: None,
        };
        assert!(member(AccessModifier::Public).inherited_by_subclass());
        assert!(member(AccessModifier::Protected).inherited_by_subclass());
        assert!(!member(AccessModifier::Private).inherited_by_subclass());
        assert!(!member(AccessModifier::PackagePrivate).inherited_by_subclass());
        assert!(member(AccessModifier::PackageProtected).inherited_by_subclass());
    }

    #[test]
    fn map_projects_found_and_preserves_both_negative_states() {
        assert_eq!(
            IndexAnswer::Found(2u32).map(|n| n + 1),
            IndexAnswer::Found(3u32)
        );
        assert_eq!(
            IndexAnswer::<u32>::NotFound.map(|n| n + 1),
            IndexAnswer::NotFound
        );
        assert_eq!(
            IndexAnswer::<u32>::Unknowable.map(|n| n + 1),
            IndexAnswer::Unknowable
        );
    }

    fn imports(source: &str) -> ImportContext {
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        assert!(program.errors.is_empty(), "{:?}", program.errors);
        ImportContext::from_statements(program.statements, &program.pools)
    }

    fn spellings(imports: &ImportContext, raw: &str) -> Vec<String> {
        imports
            .candidates(raw)
            .map(|candidate| match candidate {
                ImportCandidate::Name(name) => name.as_written().to_string(),
                ImportCandidate::Assembly(_) => "<assembly>".to_string(),
            })
            .collect()
    }

    #[test]
    fn a_bare_name_is_tried_through_explicit_imports_then_wildcards_then_as_itself() {
        let imports = imports("USING a.Base.\nUSING b.*.\nUSING c.Base.\nUSING d.*.\n");
        assert_eq!(
            spellings(&imports, "Base"),
            ["a.Base", "c.Base", "b.Base", "d.Base", "Base"]
        );
    }

    #[test]
    fn a_dotted_name_is_tried_as_written_before_any_wildcard() {
        let imports = imports("USING a.Base.\nUSING b.*.\n");
        assert_eq!(spellings(&imports, "x.Base"), ["x.Base", "b.x.Base"]);
    }

    #[test]
    fn an_assembly_import_stands_for_no_workspace_file() {
        let imports = imports("USING Dotnet.Gauge FROM ASSEMBLY.\nUSING b.*.\n");
        assert_eq!(
            spellings(&imports, "Gauge"),
            ["<assembly>", "b.Gauge", "Gauge"]
        );
    }

    /// A name reaches the same built-in type through the implicit `Progress.Lang` import, a
    /// wildcard and its qualified name, in any case, and a name that no candidate spells does not.
    #[test]
    fn a_built_in_type_is_found_through_the_imports_of_the_file() {
        let catalog = Catalog::shipped();
        let app_error = catalog
            .type_named("", "Progress.Lang.AppError")
            .expect("AppError is in the catalog");
        assert_eq!(
            ImportContext::new().builtin_type("apperror"),
            Some(app_error)
        );
        assert_eq!(
            imports("USING Progress.Lang.*.\n").builtin_type("AppError"),
            Some(app_error)
        );
        assert_eq!(
            ImportContext::new().builtin_type("Progress.Lang.AppError"),
            Some(app_error)
        );
        let hash_map = imports("USING Progress.Collections.*.\n").builtin_type("HashMap");
        assert_eq!(
            hash_map.map(|id| catalog.ty(id).name()),
            Some("Progress.Collections.HashMap")
        );
        assert_eq!(ImportContext::new().builtin_type("HashMap"), None);
        assert_eq!(ImportContext::new().builtin_type("NoSuchType"), None);
        // A type of an assembly ends the candidates: it is no built-in type.
        assert_eq!(
            imports("USING Dotnet.AppError FROM ASSEMBLY.\n").builtin_type("AppError"),
            None
        );
    }

    /// The roots that `builtin_type_named` tests before it reads the catalog are the first
    /// segments of the type names of the catalog: no type has another root, and each root has a
    /// type. Names with another root, a bare name and a name with only the root are no type.
    #[test]
    fn the_roots_name_every_built_in_type() {
        let catalog = Catalog::shipped();
        let mut used = [false; BUILTIN_ROOTS.len()];
        for id in catalog.types() {
            let name = catalog.ty(id).name();
            let (root, _) = name.split_once('.').expect("a type name is qualified");
            let at = BUILTIN_ROOTS
                .iter()
                .position(|known| *known == root)
                .unwrap_or_else(|| panic!("{name} has a root that the list does not name"));
            used[at] = true;
            assert_eq!(builtin_type_named(name), Some(id), "{name}");
            assert_eq!(
                builtin_type_named(&name.to_ascii_uppercase()),
                Some(id),
                "{name} in upper case"
            );
        }
        assert_eq!(used, [true; BUILTIN_ROOTS.len()]);
        for name in [
            "x",
            "Progress",
            "app.Util",
            "Other.Progress.Lang.Object",
            "",
        ] {
            assert_eq!(builtin_type_named(name), None, "{name:?}");
        }
    }

    #[test]
    fn the_implicit_lang_import_ranks_below_everything_the_file_writes() {
        let none = ImportContext::new();
        assert_eq!(
            spellings(&none, "AppError"),
            ["AppError", "Progress.Lang.AppError"]
        );
        assert_eq!(spellings(&none, "Thing"), ["Thing"]);

        // An explicit import of the name is its meaning, so the implicit class is
        // not a candidate at all.
        let mapped = imports("USING a.AppError.\n");
        assert_eq!(spellings(&mapped, "AppError"), ["a.AppError", "AppError"]);
    }

    #[test]
    fn the_imports_a_file_writes_are_read_at_file_level_only() {
        let imports = imports(
            "USING a.*.\nCLASS c:\n    METHOD PUBLIC VOID m():\n    END METHOD.\nEND CLASS.\n",
        );
        assert!(!imports.is_empty());
        assert!(!imports.has_unseen_imports());
        assert!(ImportContext::new().is_empty());
        assert!(
            ImportContext::new()
                .with_unseen_imports()
                .has_unseen_imports()
        );
    }
}
