//! Semantic analysis for Progress ABL source.
//!
//! The semantic layer consumes a [`Program`](oxabl_ast::Statement) AST and an
//! [`AnalysisContext`] and produces a [`Semantic`] value carrying a scope
//! tree, symbol table, resolution map, type map, and diagnostics. v1 runs
//! three passes — declare, resolve, type-check — implemented as separate
//! entry points that share walker infra (`analyze_file` composes them).
//!
//! Side tables are stored as `IndexVec<NodeId, Option<T>>` keyed by the
//! parser's monotonic [`NodeId`](oxabl_ast::NodeId). Side-table-over-mutation
//! preserved the upgrade path to cross-file analysis and Salsa-style
//! incrementality without an IR rewrite — and that bet paid: cross-file
//! resolution shipped as the [`WorkspaceIndex`] seam, consulted *during*
//! the resolve pass, with no per-file table reshaped. A cross-file hit is an
//! ordinary [`Resolution::Resolved`] against an index-synthesized symbol, so a
//! consumer reading `references` needs no second lookup path.

//! Documented OpenEdge built-in type names resolve without workspace files, to
//! the symbol of the type when no workspace class that oxabl did not look up
//! could be the one meant (see `docs/design/builtin-classes.md`). A built-in
//! reference creates no dependency edge. Member names and arity are judged by
//! `misfit` for the opt-in rules `CL006` and `CL007`.

mod binding_driver;
mod binding_log;
pub mod builtin;
mod builtins;
mod call_modes;
mod check;
mod class_file;
mod coercion;
mod database_names;
mod diagnostics;
mod dotnet;
mod index;
mod index_vec;
mod inherited;
mod misfit;
mod namespace;
mod operators;
mod overload;
mod record_scope;
mod resolve;
mod row_types;
mod scope;
mod sequence;
mod signature;
mod surface;
mod symbol;
mod types;

pub use builtins::SYSTEM_HANDLES;
pub use check::check_pass;
pub use class_file::{ClassFile, NameFit};
pub use coercion::{
    ClassLattice, Reach, assignable, assignable_strict, is_narrowing_warning, widen_primitive,
};
pub use database_names::{
    QualifiedKeys, ResolveRecords, SequenceResolution, TableResolution, relookup_table,
};
pub use diagnostics::{SEM0001, SEM0002, SEM0003, SEM0004, SEM0005};
pub use dotnet::{DotnetExpr, DotnetMemberRef, DotnetRole};
pub use index::{
    ClassDescriptor, ClassKind, ClassMembers, ClassResolution, ImportContext, IndexAnswer,
    IndexName, IndexRevision, IndexedFileId, LocateKind, Located, MemberDescriptor, MemberRecord,
    MemberType, NullIndex, PortableType, WorkspaceIndex,
};
pub use index_vec::NodeIndexVec;
pub use inherited::{
    InheritedBinding, InheritedKind, InheritedRecord, InheritedRecords, inherited_records,
};
pub use misfit::{
    CallMisfit, MisfitKind, TypeStop, UnknownBuiltinMember, builtin_call_misfit,
    unknown_builtin_member, unreached_member,
};
pub use namespace::{NUM_NAMESPACES, NamespaceId};
pub use operators::{binary_op_result, unary_negate_result, unary_not_result};
pub use overload::{CallReach, reachable_overloads};
pub use resolve::{
    Resolution, UnresolvedReason, declare_pass, resolve_pass, run_miss_is_reported,
    run_target_climbs_out, type_operand,
};
pub use row_types::{RowParams, RowRef};
pub use scope::{BindingIter, BindingMap, Scope, ScopeBindings, ScopeId, ScopeKind, ScopeTree};
pub use sequence::{SequenceDatabase, SequenceOperand, sequence_operand};
pub use signature::{
    CallParam, CallParamKind, MemberParam, MemberParamShape, Param, ParamMode, ParamShape,
    ProgramSignatures, Signature, call_param_of, member_params,
};
pub use surface::{
    ClassList, ClassListing, ClassRef, ClassSource, ClassSurface, MAX_SUPERTYPES, MemberOrigin,
    MemberReach, MemberSignature, SurfaceMember, WorkspaceClasses, class_surface, member_class,
    resolve_named,
};
pub use symbol::{
    BuiltinUses, ClassLookup, Overload, OverloadIter, Overloads, RecordSource, Site, SiteTarget,
    SupertypeRef, Supertypes, Symbol, SymbolFlags, SymbolId, SymbolKind, SymbolTable, UnlinkedRun,
    UnresolvedTypeRef,
};
pub use types::{AblType, PrimitiveTy, ResolvedType};

use oxabl_ast::{AstPools, NodeId, Span};
use oxabl_common::{Diagnostic, FileId, LintSeverityMap, VirtualSpan};
use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_schema::{LookupKey, Schema, SchemaRevision, TableId};
use rustc_hash::{FxHashMap, FxHashSet};

/// What kind of source is being analyzed as the root buffer.
///
/// Include fragments are textual splices whose surrounding declarations and
/// usage counts live in an includer that is absent when the fragment is opened
/// directly. The default remains a complete compilation unit so callers with
/// no path identity keep the established behavior.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum SourceContext {
    #[default]
    CompilationUnit,
    IncludeFragment,
}

impl SourceContext {
    pub fn is_include_fragment(self) -> bool {
        self == Self::IncludeFragment
    }

    pub fn as_str(self) -> &'static str {
        match self {
            Self::CompilationUnit => "compilation_unit",
            Self::IncludeFragment => "include_fragment",
        }
    }
}

/// Which include file wrote a part of an expanded source.
pub trait IncludedSources: std::fmt::Debug + Sync {
    /// The include file whose expansion holds `offset` of
    /// [`AnalysisContext::source`], the innermost one, or `None` for the root
    /// file's own text.
    fn included_path(&self, offset: u32) -> Option<&std::path::Path>;
}

/// Input to [`analyze_file`] and the per-pass entry points.
///
/// The context never takes ownership of any data — the caller holds the AST,
/// the preprocessor output, the schema, and the workspace index.
/// `schema_loaded` is an explicit flag so schema-dependent diagnostics can
/// suppress silently when a `.df` was not loaded; it is independent of
/// `Schema::is_empty()` because an intentionally empty `.df` should still read
/// as "loaded". `index_loaded` plays the same role for the workspace index.
pub struct AnalysisContext<'a> {
    pub file_id: FileId,
    pub source: &'a str,
    pub schema: &'a Schema,
    pub schema_loaded: bool,
    /// Answers to the four cross-file questions. Always a live handle —
    /// [`NullIndex`] when the caller supplied none — so resolution code can
    /// query unconditionally.
    pub index: &'a dyn WorkspaceIndex,
    /// Whether [`index`](Self::index) is a real index rather than
    /// [`NullIndex`]. This is what decides the *meaning* of a miss: with no
    /// index attached a cross-file name stays
    /// [`UnresolvedReason::External`] ("we did not look"), and only a loaded
    /// index turns a miss into [`UnresolvedReason::AbsentFromWorkspace`].
    pub index_loaded: bool,
    /// Whether the attached index has anywhere to search, from
    /// [`WorkspaceIndex::searches_any_path`].
    ///
    /// Separate from [`index_loaded`](Self::index_loaded) because the two answer
    /// different questions and a run can be in either combination: an index with
    /// a seeded file list but no configured path is loaded and searches nothing,
    /// and it can still link a `SHARED` producer. What this decides is only the
    /// *meaning of a miss* — with nowhere to look, a miss stays
    /// [`UnresolvedReason::External`] rather than becoming a claim about the
    /// workspace. It also keeps the browser, which has no filesystem, from
    /// diverging from the CLI.
    pub index_searches_paths: bool,
    /// Resolved per-rule lint severity overrides. Empty (the default) means
    /// every lint rule keeps its built-in severity. `oxabl_lint::lint_file`
    /// consults this to skip *off* rules and remap emitted severities (KTD6);
    /// the semantic passes themselves ignore it.
    pub lint_severities: LintSeverityMap,
    /// Whether the root is a complete compilation unit or an include fragment
    /// opened without its textual includer.
    pub source_context: SourceContext,
    /// The parts of [`source`](Self::source) that include files wrote, sorted
    /// and disjoint. Empty when nothing was expanded or the source is the
    /// root's own text.
    pub include_regions: &'a [Span],
    /// The include file that wrote each part of [`source`](Self::source), for a
    /// rule that judges a statement by the file that holds it.
    pub included: Option<&'a dyn IncludedSources>,
    /// Lower-cased class name prefixes from `[build.external_packages]` that
    /// external libraries may supply.
    pub external_packages: &'a [String],
    /// Whether the workspace names .NET assemblies or unlisted include path
    /// entries (`$LIB:`, unresolved `$DLC`), so a missing class name cannot be
    /// proved absent.
    pub workspace_class_listing_opaque: bool,
    /// Whether the parser recovered from an error in this file. A rule that
    /// needs the file's statements to be where the author put them reads this.
    pub parse_recovered: bool,
    /// The tokens [`source`](Self::source) was parsed from, when the caller
    /// has them; empty otherwise, and a pass that needs them lexes again.
    pub tokens: &'a [oxabl_lexer::Token],
    /// Offsets in [`source`](Self::source) where the preprocessor replaced a
    /// reference with no text (an include it did not find, a `{&name}` with
    /// no value), sorted. The compiler may see text there.
    pub elided: &'a [u32],
    /// The offsets of [`elided`](Self::elided) where an include did not
    /// arrive, sorted. Statements the include held may sit there.
    pub elided_includes: &'a [u32],
    /// Whether the resolve pass records where each name is written
    /// ([`SymbolTable::sites`]), for editor navigation. Off by default.
    pub record_sites: bool,
    /// The block statements whose `END` the end of the text replaced
    /// (`oxabl_parser::Program::unclosed_blocks`). Their scopes run to the end
    /// of the text.
    pub unclosed_blocks: &'a [NodeId],
    /// The ranges that the parser read and kept in no node
    /// (`oxabl_parser::Program::dropped_ranges`). A schema of two or more
    /// databases needs them, so `None` is not an empty list.
    pub dropped_ranges: Option<&'a [Span]>,
    /// The catalog of .NET types, when the project configured one. With none,
    /// a .NET type name resolves as it did before the catalog existed: it is
    /// never reported as undefined, and its members are never judged.
    pub dotnet: Option<&'a oxabl_dotnet::DotnetCatalog>,
    /// Where the analysed class file sits on the include paths. `None` for a
    /// file that is no class file, or that no include path holds.
    pub class_file: Option<&'a ClassFile>,
    /// Whether the project's OpenEdge is newer than the catalog of built-in types, so that
    /// the absence of a member or an overload there proves nothing.
    pub builtin_catalog_behind: bool,
    /// What the preprocessor chose of [`source`](Self::source). `None` when
    /// nothing was expanded.
    pub build_choices: Option<&'a dyn BuildChoices>,
    /// Interned names and flat expression arena for the parsed AST.
    pub pools: &'a AstPools,
}

/// What the preprocessor chose of an expanded source, asked for one byte at a
/// time so that a run that never asks pays nothing.
pub trait BuildChoices {
    /// Whether the byte at `offset` is part of the value of a `{&name}` or an
    /// include argument, or stands in a branch of an `&IF`.
    fn chosen(&self, offset: u32) -> bool;

    /// Whether an `&IF` chain starts or ends between the bytes at `after` and
    /// `before`, so that another build can have other text there.
    fn chain_between(&self, after: u32, before: u32) -> bool;
}

impl<'a> AnalysisContext<'a> {
    /// Construct a context with no workspace index.
    ///
    /// `pools` are the name and expression pools of the parsed program
    /// (`oxabl_parser::Program::pools`). They are an argument, not a builder
    /// step: every pass reads the AST through them, so a context without the
    /// program's pools cannot be built. A cross-file index is an addition, and
    /// every caller that has nothing to say about one keeps the single-file
    /// behavior by saying nothing.
    pub fn new(file_id: FileId, source: &'a str, schema: &'a Schema, pools: &'a AstPools) -> Self {
        AnalysisContext {
            file_id,
            source,
            schema,
            schema_loaded: !schema.is_empty(),
            index: &NullIndex,
            index_loaded: false,
            index_searches_paths: false,
            lint_severities: LintSeverityMap::new(),
            source_context: SourceContext::CompilationUnit,
            include_regions: &[],
            included: None,
            external_packages: &[],
            workspace_class_listing_opaque: false,
            parse_recovered: false,
            tokens: &[],
            elided: &[],
            elided_includes: &[],
            record_sites: false,
            unclosed_blocks: &[],
            dropped_ranges: None,
            dotnet: None,
            class_file: None,
            builtin_catalog_behind: false,
            build_choices: None,
            pools,
        }
    }

    /// Attach what the preprocessor chose (builder-style).
    pub fn with_build_choices(mut self, choices: &'a dyn BuildChoices) -> Self {
        self.build_choices = Some(choices);
        self
    }

    /// Record the blocks that the end of the text closed (builder-style).
    pub fn with_unclosed_blocks(mut self, blocks: &'a [NodeId]) -> Self {
        self.unclosed_blocks = blocks;
        self
    }

    /// Record the ranges that the parser kept in no node (builder-style); see
    /// [`dropped_ranges`](Self::dropped_ranges).
    pub fn with_dropped_ranges(mut self, ranges: &'a [Span]) -> Self {
        self.dropped_ranges = Some(ranges);
        self
    }

    /// Record navigation sites (builder-style); see
    /// [`record_sites`](Self::record_sites).
    pub fn with_sites(mut self, record: bool) -> Self {
        self.record_sites = record;
        self
    }

    /// Attach the file's place on the include paths (builder-style).
    pub fn with_class_file(mut self, class_file: Option<&'a ClassFile>) -> Self {
        self.class_file = class_file;
        self
    }

    /// Attach the tokens the source was parsed from (builder-style).
    pub fn with_tokens(mut self, tokens: &'a [oxabl_lexer::Token]) -> Self {
        self.tokens = tokens;
        self
    }

    /// Record where the preprocessor replaced a reference with no text
    /// (builder-style). `offsets` must be sorted.
    pub fn with_elided(mut self, offsets: &'a [u32]) -> Self {
        self.elided = offsets;
        self
    }

    /// Record where an include did not arrive (builder-style). `offsets` must
    /// be sorted.
    pub fn with_elided_includes(mut self, offsets: &'a [u32]) -> Self {
        self.elided_includes = offsets;
        self
    }

    /// Record that the parser recovered from an error in the file
    /// (builder-style).
    pub fn with_parse_recovered(mut self, recovered: bool) -> Self {
        self.parse_recovered = recovered;
        self
    }

    /// Record which parts of the source an include file wrote (builder-style).
    pub fn with_include_regions(mut self, regions: &'a [Span]) -> Self {
        self.include_regions = regions;
        self
    }

    /// Record which include file wrote each part of the source (builder-style).
    pub fn with_included_sources(mut self, included: &'a dyn IncludedSources) -> Self {
        self.included = Some(included);
        self
    }

    /// Record lower-cased external package prefixes (builder-style).
    pub fn with_external_packages(mut self, prefixes: &'a [String]) -> Self {
        self.external_packages = prefixes;
        self
    }

    /// Record whether the workspace class listing is opaque because of .NET
    /// assemblies or unlisted include paths (builder-style).
    pub fn with_workspace_class_listing_opaque(mut self, opaque: bool) -> Self {
        self.workspace_class_listing_opaque = opaque;
        self
    }

    /// Record that the project's OpenEdge is newer than the catalog of built-in types
    /// (builder-style).
    pub fn with_builtin_catalog_behind(mut self, behind: bool) -> Self {
        self.builtin_catalog_behind = behind;
        self
    }

    /// Whether `span` starts in text an include file wrote.
    pub fn in_include(&self, span: Span) -> bool {
        self.include_regions
            .binary_search_by(|r| {
                if span.start < r.start {
                    std::cmp::Ordering::Greater
                } else if span.start >= r.end {
                    std::cmp::Ordering::Less
                } else {
                    std::cmp::Ordering::Equal
                }
            })
            .is_ok()
    }

    /// Attach resolved lint severity overrides to this context (builder-style).
    pub fn with_lint_severities(mut self, severities: LintSeverityMap) -> Self {
        self.lint_severities = severities;
        self
    }

    /// Classify the root buffer for resolution and lint coverage.
    pub fn with_source_context(mut self, source_context: SourceContext) -> Self {
        self.source_context = source_context;
        self
    }

    /// Attach a workspace index to this context (builder-style). Accepts
    /// anything that borrows as `&dyn WorkspaceIndex`, so a language server
    /// holding an `Arc<dyn WorkspaceIndex>` passes `&*arc`.
    ///
    /// [`index_loaded`](Self::index_loaded) is **derived from the handle**, not
    /// asserted: only [`NullIndex`] may report [`IndexRevision::ABSENT`], so a
    /// handle that knows nothing cannot be talked into claiming it was
    /// consulted. Setting the flag unconditionally would let
    /// `with_index(&NullIndex)` turn a miss into
    /// [`UnresolvedReason::AbsentFromWorkspace`] — a fact about the workspace —
    /// when nothing was looked at.
    pub fn with_index(mut self, index: &'a dyn WorkspaceIndex) -> Self {
        self.index = index;
        self.index_loaded = index.revision() != IndexRevision::ABSENT;
        self.index_searches_paths = index.searches_any_path();
        self.dotnet = self.dotnet.or_else(|| index.dotnet());
        self
    }

    /// Attach the catalog of .NET types (builder-style). It outranks the one
    /// the index offers, so a caller that holds a catalog of its own wins.
    pub fn with_dotnet(mut self, catalog: Option<&'a oxabl_dotnet::DotnetCatalog>) -> Self {
        self.dotnet = catalog.or(self.dotnet);
        self
    }
}

/// Output of `analyze_file`. Phases 3 and 4a populate `scope_tree`,
/// `symbols`, `references`, `types` (declaration entries), and
/// `diagnostics`; Phase 4b extends `types` with expression-body entries.
pub struct Semantic {
    pub scope_tree: ScopeTree,
    pub symbols: SymbolTable,
    pub references: NodeIndexVec<Resolution>,
    pub types: NodeIndexVec<ResolvedType>,
    pub schema_revision: SchemaRevision,
    /// Generation of the workspace index this result was computed under.
    /// [`IndexRevision::ABSENT`] when no index was attached, so "analyzed
    /// single-file" is distinguishable from "analyzed against an index" in the
    /// output itself.
    pub index_revision: IndexRevision,
    pub diagnostics: Vec<Diagnostic>,
    /// The root-source classification this model was analyzed under.
    pub source_context: SourceContext,
    /// The names that the source writes for tables and fields of the schema,
    /// in walk order; a name that is walked twice is listed twice.
    pub lookups: Vec<SemanticLookup>,
    /// [`ResolveRecords`], which holds the tables of several databases.
    records: ResolveRecords,
}

/// A written name of a schema table or field, for a reader that counts uses.
/// A name that a local buffer or temp-table answers is none.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SemanticLookup {
    /// The table part of `db.table`, or the field part of `table.field`.
    pub span: Span,
    pub table: TableId,
    pub named: Named,
}

/// What [`SemanticLookup::span`] names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Named {
    Table,
    /// The field at this position of `Table::fields`, in a declaration or a
    /// trigger header that no reference stands for.
    Field(u16),
    /// The table, in text that no statement model reads: it is a use that the
    /// rows of a reader cannot hold.
    SkippedTable,
    /// `held.table` where `held` may be a record that the file does not show,
    /// so the name may be a field: no use of the table is established.
    UnplacedTable,
    /// The field at this position of `Table::fields`, in an `EXCEPT` list:
    /// the program names it and does not access it.
    ExceptedField(u16),
    /// The field at this position of `Table::fields`, named through a
    /// temp-table that copies it with `LIKE`: no access of the database field.
    CopiedField(u16),
}

impl Semantic {
    /// What each table name means in a schema of two or more databases, by the
    /// span of the written name, with the key that a schema change reaches it
    /// by. Empty with one database.
    pub fn table_resolutions(&self) -> &FxHashMap<Span, (TableResolution, LookupKey)> {
        &self.records.databases().table_resolutions
    }

    /// What each sequence use means in a schema of two or more databases, by
    /// the span of the written name, with the key that a schema change reaches
    /// it by. Empty with one database.
    pub fn sequence_resolutions(&self) -> &FxHashMap<Span, (SequenceResolution, LookupKey)> {
        &self.records.databases().sequence_resolutions
    }

    /// Each operand of a statement that names a table and that no node of the
    /// AST holds, by its span. Empty with one database.
    pub fn operand_resolutions(&self) -> &FxHashMap<Span, (TableResolution, LookupKey)> {
        &self.records.databases().operand_resolutions
    }

    /// The operands of [`operand_resolutions`](Self::operand_resolutions) that
    /// their statement form names as a table. The others are words that may be
    /// a table, which only a consumer that must not miss one reads.
    pub fn table_operands(&self) -> &FxHashSet<Span> {
        &self.records.databases().table_operands
    }

    /// What the bound default buffers give for each unqualified table name that
    /// one binds. When an exact table name answered first, it is what they
    /// would give. Empty with one database.
    pub fn table_bindings(&self) -> &FxHashMap<Span, oxabl_schema::Binding> {
        &self.records.databases().table_bindings
    }

    /// The key of each lookup that answered no table or sequence, by the span
    /// of the written name: a schema change may give it an answer. Empty with
    /// one database.
    pub fn unanswered_lookups(&self) -> &FxHashSet<(Span, LookupKey)> {
        &self.records.databases().unanswered_lookups
    }

    /// The folded `x` of each field-position `x.y` where `x` is a record and
    /// no database: a database or an alias `x` that a later layout adds could
    /// take the name. Empty with one database.
    pub fn field_qualifiers(&self) -> &FxHashSet<OxablAtom> {
        &self.records.databases().field_qualifiers
    }

    /// A statement names more tables than oxabl reads, so the tables above are
    /// not all that the file names. `false` with one database.
    pub fn operands_truncated(&self) -> bool {
        self.records.databases().operands_truncated
    }

    /// The `db.name` of each id of the tables above and of the symbols. Empty
    /// with one database.
    pub fn qualified_keys(&self) -> &QualifiedKeys {
        &self.records.databases().qualified_keys
    }

    /// The bound default buffers at byte `offset` of the analyzed text, from
    /// what the file writes before it. `schema` is the one of the analysis.
    /// `None` with one database.
    pub fn bindings_at(
        &self,
        schema: &oxabl_schema::Schema,
        offset: u32,
    ) -> Option<oxabl_schema::Bindings> {
        debug_assert_eq!(schema.revision(), self.schema_revision);
        self.records.databases().binding_log.replay(schema, offset)
    }

    /// The built-in types and member rows that the file uses, each sorted by id: what find
    /// references of a built-in name reads from each file of the workspace.
    pub fn builtin_uses(&self) -> &BuiltinUses {
        self.symbols.builtin_uses()
    }
}

/// Run every semantic pass over `program` and return a [`Semantic`]. v1
/// runs all three passes: declare (Phase 3), resolve (Phase 4a), and
/// type-check (Phase 4b). The resulting `Semantic` carries fully populated
/// scope tree, symbol table, reference map, and type map.
///
/// `program` is the top-level [`StmtList`](oxabl_ast::StmtList) of the parse
/// whose pools `ctx` carries (`Program::statements`).
pub fn analyze_file(program: oxabl_ast::StmtList, ctx: &AnalysisContext) -> Semantic {
    analyze(program, ctx, true)
}

/// [`analyze_file`] without the type-check pass.
///
/// The scope tree, symbol table and reference map are the ones `analyze_file`
/// builds: the type-check pass only reads them. The `types` table holds the
/// declaration entries and none for an expression, so use this only where no
/// reader looks an expression's type up, as when only dependency edges are wanted.
pub fn analyze_file_untyped(program: oxabl_ast::StmtList, ctx: &AnalysisContext) -> Semantic {
    analyze(program, ctx, false)
}

fn analyze(program: oxabl_ast::StmtList, ctx: &AnalysisContext, type_check: bool) -> Semantic {
    let (scope_tree, mut symbols, mut diagnostics, declare_revision) = declare_pass(program, ctx);
    let (mut references, mut types, resolve_diags, mut records) =
        resolve_pass(program, ctx, &scope_tree, &mut symbols, declare_revision);
    diagnostics.extend(resolve_diags);
    if ctx.source_context.is_include_fragment() {
        soften_includer_dependent_misses(&mut references);
        symbols.soften_fragment_type_misses();
    }
    if type_check {
        let check_diags = check_pass(program, ctx, &scope_tree, &symbols, &references, &mut types);
        diagnostics.extend(check_diags);
    }
    call_modes::settle(ctx.pools, &mut symbols, &references, &types);
    if ctx.schema.is_multi() {
        let keys = QualifiedKeys::of(ctx.schema, &records, &symbols);
        records.databases_mut().qualified_keys = keys;
    }
    Semantic {
        scope_tree,
        symbols,
        references,
        types,
        schema_revision: ctx.schema.revision(),
        index_revision: ctx.index.revision(),
        diagnostics,
        source_context: ctx.source_context,
        lookups: std::mem::take(&mut records.lookups),
        records,
    }
}

/// Reclassify only misses whose answer could change when this fragment is
/// textually spliced into its includer.
///
/// A local miss is always context-dependent. An unqualified workspace miss may
/// be changed by a `USING` import in the includer. Qualified names and
/// file-shaped `RUN missing.p` targets remain hard workspace facts.
fn soften_includer_dependent_misses(references: &mut NodeIndexVec<Resolution>) {
    for (_, resolution) in references.iter_mut() {
        let Resolution::Unresolved { name, reason } = resolution else {
            continue;
        };
        let includer_dependent = *reason == UnresolvedReason::NotInScope
            || (*reason == UnresolvedReason::AbsentFromWorkspace && !name.as_str().contains('.'));
        if includer_dependent {
            *reason = UnresolvedReason::External;
        }
    }
}

/// Stamp a [`VirtualSpan`] with this context's [`FileId`] to produce a
/// [`FileSpan`](oxabl_common::FileSpan). The offsets pass through unchanged:
/// this crate analyzes one already-expanded buffer and has no expansion table
/// to consult.
///
/// **Preprocessor translation does not happen here.** Turning an expanded-text
/// offset back into a real `(file, offset)` pair is `oxabl_analyze`'s job —
/// `ExpandedFile::resolve_span` in `crates/oxabl_analyze/src/collect.rs` owns
/// the flattened virtual-to-real table and rewrites every diagnostic's span
/// (and each of its labels) after the semantic passes have run. So the
/// `file_id` a semantic diagnostic carries is the *root buffer's*, and it is
/// only correct because `oxabl_analyze` re-anchors it downstream. Do not add
/// an expansion lookup to this function: the semantic crate does not depend on
/// `oxabl_preprocessor`, and duplicating the table here would give the
/// workspace two of them.
pub fn resolve_span(ctx: &AnalysisContext, vs: VirtualSpan) -> oxabl_common::FileSpan {
    oxabl_common::FileSpan {
        file: ctx.file_id,
        span: oxabl_ast::Span {
            start: vs.start,
            end: vs.end,
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The pools of a context that reads no AST.
    static NO_POOLS: oxabl_ast::AstPools = oxabl_ast::AstPools::new();
    use std::sync::Arc;

    /// Minimal index that answers `Found` for one class and carries a
    /// non-absent revision, so a test can tell it apart from [`NullIndex`].
    struct StubIndex;

    const STUB_REVISION: IndexRevision = IndexRevision::new(7);

    impl WorkspaceIndex for StubIndex {
        fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>> {
            if name == &IndexName::new("app.thing") {
                IndexAnswer::Found(Arc::new(ClassDescriptor {
                    name: name.clone(),
                    members_complete: true,
                    other_names: Vec::new(),
                    is_abstract: false,
                    file: IndexedFileId::new(3),
                    kind: ClassKind::Class,
                    inherits: None,
                    implements: Vec::new(),
                    imports: Arc::default(),
                }))
            } else {
                IndexAnswer::NotFound
            }
        }

        fn class_members(&self, _class: &IndexName) -> IndexAnswer<Arc<ClassMembers>> {
            IndexAnswer::NotFound
        }

        fn program(&self, _target: &IndexName) -> IndexAnswer<IndexedFileId> {
            IndexAnswer::Unknowable
        }

        fn shared_producer(&self, _name: &IndexName) -> IndexAnswer<IndexedFileId> {
            IndexAnswer::NotFound
        }

        fn revision(&self) -> IndexRevision {
            STUB_REVISION
        }
    }

    #[test]
    fn new_context_has_no_index_loaded() {
        let schema = Schema::empty();
        let ctx = AnalysisContext::new(FileId::UNKNOWN, "", &schema, &NO_POOLS);
        assert!(!ctx.index_loaded);
        assert_eq!(ctx.index.revision(), IndexRevision::ABSENT);
    }

    #[test]
    fn the_untyped_analysis_builds_the_same_symbols_references_and_diagnostics() {
        let schema = Schema::empty();
        let source = "DEFINE VARIABLE n AS INTEGER NO-UNDO.\nn = 1 + 2.\nMESSAGE missing.";
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools);

        let typed = analyze_file(program.statements, &ctx);
        let untyped = analyze_file_untyped(program.statements, &ctx);

        assert_eq!(untyped.symbols.iter().count(), typed.symbols.iter().count());
        let resolutions = |sem: &Semantic| -> Vec<_> {
            sem.references
                .iter()
                .map(|(id, resolution)| (id, resolution.clone()))
                .collect()
        };
        assert_eq!(resolutions(&untyped), resolutions(&typed));
        assert_eq!(untyped.diagnostics.len(), typed.diagnostics.len());
    }

    #[test]
    fn fragment_context_softens_local_misses_before_checking() {
        let schema = Schema::empty();
        let source = "MESSAGE missing.";
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();

        let unit = analyze_file(
            program.statements,
            &AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools),
        );
        assert!(unit.references.iter().any(|(_, resolution)| matches!(
            resolution,
            Resolution::Unresolved {
                reason: UnresolvedReason::NotInScope,
                ..
            }
        )));

        let fragment = analyze_file(
            program.statements,
            &AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
                .with_source_context(SourceContext::IncludeFragment),
        );
        assert!(fragment.source_context.is_include_fragment());
        assert!(fragment.references.iter().any(|(_, resolution)| matches!(
            resolution,
            Resolution::Unresolved {
                reason: UnresolvedReason::External,
                ..
            }
        )));
        assert!(!fragment.references.iter().any(|(_, resolution)| matches!(
            resolution,
            Resolution::Unresolved {
                reason: UnresolvedReason::NotInScope,
                ..
            }
        )));
    }

    #[test]
    fn with_index_marks_loaded_and_installs_the_handle() {
        let schema = Schema::empty();
        let stub = StubIndex;
        let ctx = AnalysisContext::new(FileId::UNKNOWN, "", &schema, &NO_POOLS).with_index(&stub);
        assert!(ctx.index_loaded);
        // The handle the passes see is the one supplied, not the null index.
        assert_eq!(ctx.index.revision(), STUB_REVISION);
        assert!(matches!(
            ctx.index.class(&IndexName::new("App.Thing")),
            IndexAnswer::Found(_)
        ));
        assert_eq!(
            ctx.index.program(&IndexName::new("thing.p")),
            IndexAnswer::Unknowable
        );
    }

    #[test]
    fn with_index_of_the_null_index_leaves_the_flag_clear() {
        // The flag is derived from the handle, so routing `NullIndex` through
        // the builder cannot claim an index was consulted — a miss has to stay
        // `External` ("we did not look") rather than becoming a claim about
        // what the workspace contains.
        let schema = Schema::empty();
        let ctx =
            AnalysisContext::new(FileId::UNKNOWN, "", &schema, &NO_POOLS).with_index(&NullIndex);
        assert!(!ctx.index_loaded);
        assert_eq!(ctx.index.revision(), IndexRevision::ABSENT);
    }

    #[test]
    fn with_index_accepts_a_shared_handle() {
        // KTD8: the language server clones an `Arc<dyn WorkspaceIndex>` into
        // its config and borrows it into the `&dyn` slot.
        let schema = Schema::empty();
        let shared: Arc<dyn WorkspaceIndex> = Arc::new(StubIndex);
        let ctx =
            AnalysisContext::new(FileId::UNKNOWN, "", &schema, &NO_POOLS).with_index(&*shared);
        assert!(ctx.index_loaded);
        assert_eq!(ctx.index.revision(), STUB_REVISION);
    }

    #[test]
    fn semantic_records_whether_an_index_was_attached() {
        let schema = Schema::empty();
        let source = "DEFINE VARIABLE i AS INTEGER NO-UNDO.";
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();

        let without = analyze_file(
            program.statements,
            &AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools),
        );
        let stub = StubIndex;
        let with = analyze_file(
            program.statements,
            &AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
                .with_index(&stub),
        );

        assert_eq!(without.index_revision, IndexRevision::ABSENT);
        assert_eq!(with.index_revision, STUB_REVISION);
        assert_ne!(without.index_revision, with.index_revision);
        // Attaching an index changes nothing else in this unit.
        assert_eq!(without.symbols.len(), with.symbols.len());
        assert_eq!(without.diagnostics.len(), with.diagnostics.len());
    }
}
