//! Declare (and, eventually, resolve) pass.
//!
//! v1 ships the declare half: walk every statement the parser emits, open
//! and close scopes, and insert [`Symbol`] records into the scope they
//! belong to. The resolve half (Phase 4a) walks the same tree again to
//! populate `references`; the two halves share the walker infrastructure
//! which is why they live in one module.
//!
//! Declaration forms handled in v1:
//! - DEFINE VARIABLE / VAR (emitted as [`StatementKind::VariableDeclaration`])
//! - DEFINE PARAMETER
//! - DEFINE TEMP-TABLE (plus its fields)
//! - DEFINE BUFFER
//! - DEFINE STREAM / FRAME / EVENT / PROPERTY / DATASET / DATA-SOURCE
//! - PROCEDURE / FUNCTION
//! - CLASS / INTERFACE, METHOD, CONSTRUCTOR, DESTRUCTOR
//! - CATCH (its error variable)
//! - DO counter variable
//! - FOR EACH implicit buffer
//!
//! Diagnostics emitted:
//! - `SEM0001` — duplicate declaration in the same scope & namespace
//! - `SEM0002` — SHARED / NEW SHARED boundary mismatch (declare pass)
//! - `SEM0003` — BLOB/CLOB used as a local variable type

mod field_position;
mod named_fields;

use std::sync::Arc;

use oxabl_ast::{
    AccessModifier, AstPools, BufferTarget, CreateHandle, CreateTarget, DataRelation,
    DataSourceKeys, DataType, DbTriggerEvent, DisplayItem, ExprId, ExprList, Expression,
    ExpressionKind, FoldedNameId, FoldedNames, FrameField, HandleParamKind, HeaderRecordList,
    HeaderStrength, Identifier, JoinRecordList, Literal, NodeId, OnAction, OnKind,
    ParameterDirection, ParameterExtent, ParameterType, ParentIdRelation, PersistentRunTarget,
    QueryRecordList, RunTarget, Span, Statement, StatementKind, StmtId, StmtList, StreamOperation,
    SubscribeTarget, TempTableIndex, TypeArgsId, TypeArguments, TypeSource, UsingSource,
};
use oxabl_common::{Diagnostic, VirtualSpan};
use oxabl_lexer::is_builtin_function;
use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_schema::{
    Binding, Cell, DatabaseScope, FieldResolution, Lookup, LookupKey, LookupKind, NotKnownReason,
    Operand, SchemaRevision, StatementForm, TableId, TableOperand, TaintAt, UnitKind, cell,
    range_operands, record_function_operand, statement_operands,
};
use rustc_hash::{FxHashMap, FxHashSet};
use smallvec::SmallVec;

use self::field_position::FieldPosition;

use crate::binding_driver::{
    Driver, Place, Position, bound_resolution, trigger_event, trigger_unit,
};
use crate::builtin::format::member_flags;
use crate::builtin::{
    BuiltinMemberId, BuiltinMemberKind, BuiltinNameId, BuiltinParam, BuiltinRun, BuiltinShape,
    BuiltinType, BuiltinTypeId, Catalog, Extent, MemberView, Tail, hash_member_name,
    may_be_object_member,
};
use crate::call_modes::{OpenCall, may_write_back, written_node};
use crate::database_names::{
    DatabaseRecords, ResolveRecords, SequenceResolution, TableResolution, abbreviates,
    certain_table, could_name_a_table, runtime_table_use, sequence_use, table_use,
};
use crate::dotnet::{DotnetExpr, DotnetRole, MemberJudgement, judge_member};
use crate::index::builtin_type_named;
use crate::index::{ImportCandidate, Spelling};
use crate::inherited::{ChainStart, InheritedBinding, InheritedRecords, chain_records};
use crate::record_scope::RecordScope;
use crate::row_types::{RowRef, builtin_primitive};
use crate::signature::{MemberParamShape, ParamMode};
use crate::symbol::{Overload, RecordSource};
use crate::{
    AnalysisContext, BindingMap, ClassKind, ClassLookup, ClassMembers, ImportContext, IndexAnswer,
    IndexName, IndexedFileId, LocateKind, Located, MemberDescriptor, MemberParam, MemberRecord,
    MemberType, Named, NamespaceId, NodeIndexVec, ResolvedType, ScopeId, ScopeKind, ScopeTree,
    SemanticLookup, Site, SiteTarget, SupertypeRef, Supertypes, Symbol, SymbolFlags, SymbolId,
    SymbolKind, SymbolTable, UnlinkedRun, UnresolvedTypeRef, WorkspaceIndex, builtins, diagnostics,
    resolve_span,
};
use oxabl_dotnet::DotnetTypeId;

fn method_signature(parameters: StmtList, pools: &AstPools) -> Vec<String> {
    pools
        .stmt_iter(parameters)
        .filter_map(|parameter| {
            let StatementKind::DefineParameter {
                direction,
                param_type,
            } = &parameter.kind
            else {
                return None;
            };
            let direction = match direction {
                ParameterDirection::Input => "in",
                ParameterDirection::Output => "out",
                ParameterDirection::InputOutput => "inout",
                ParameterDirection::Return => "return",
            };
            let shape = match param_type {
                ParameterType::Variable {
                    type_source,
                    extent,
                    ..
                } => match type_source {
                    TypeSource::Explicit(ty) => {
                        format!("value:{}{}", canonical_data_type(ty), extent_key(*extent))
                    }
                    TypeSource::Like { source } => {
                        format!(
                            "like:{}{}",
                            pools.ident(*source).to_ascii_lowercase(),
                            extent_key(*extent)
                        )
                    }
                },
                ParameterType::Handle { kind, passing, .. } => format!(
                    "handle:{kind:?}:{}:{}:{}",
                    passing.append, passing.bind, passing.by_value
                ),
                ParameterType::Buffer { target, .. } => {
                    format!("buffer:{}", pools.ident(*target).to_ascii_lowercase())
                }
            };
            Some(format!("{direction}:{shape}"))
        })
        .collect()
}

/// Part of a method signature: array and scalar parameters differ, and so do
/// arrays of different sizes. An extent the parser cannot read matches nothing,
/// so an unknown size never reports a duplicate.
fn extent_key(extent: Option<ParameterExtent>) -> String {
    match extent {
        None => String::new(),
        Some(ParameterExtent::Indeterminate) => "[]".to_string(),
        Some(ParameterExtent::Fixed(n)) => format!("[{n}]"),
        Some(ParameterExtent::Unresolved(span)) => format!("[?{}]", span.start),
    }
}

fn canonical_data_type(ty: &DataType) -> String {
    match ty {
        DataType::Class(name) => format!("class:{}", name.to_ascii_lowercase()),
        DataType::Generic(generic) => format!("class:{}", generic.class.to_ascii_lowercase()),
        DataType::PreprocIf(branches) => {
            let mut parts = vec![canonical_data_type(&branches.then_branch)];
            parts.extend(
                branches
                    .elseif_branches
                    .iter()
                    .map(|(_, ty)| canonical_data_type(ty)),
            );
            parts.push(
                branches
                    .else_branch
                    .as_ref()
                    .map_or_else(|| "none".to_string(), canonical_data_type),
            );
            format!("preproc:{}", parts.join("|"))
        }
        _ => format!("{ty:?}").to_ascii_lowercase(),
    }
}

/// Resolution of a single reference site. Populated by Phase 4a; the type
/// is defined here so the declare pass can ship without `references` being
/// `()`-typed.
///
/// `Unresolved` carries the case-folded atom of the identifier so lint
/// diagnostics (`LINT0001`) don't need to reslice the source span at emit
/// time. See plan §C5 for the trade-off.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Resolution {
    Resolved(crate::SymbolId),
    Unresolved {
        name: OxablAtom,
        reason: UnresolvedReason,
    },
}

// A file has one slot for each AST node in the reference table.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Option<Resolution>>() <= 16);

/// Reason a reference did not resolve. See plan §Resolution.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnresolvedReason {
    NotInScope,
    /// USING import, `RUN "x"`, `DYNAMIC-FUNCTION`, dynamic buffer op — any
    /// reference outside the single-file unit that no workspace index was
    /// present to answer. Every lint rule skip-lists this reason, so it is
    /// the *suppression* state: "we did not look", not "we looked and
    /// failed".
    External,
    /// Field / table reference that needs a schema we don't have loaded.
    NoSchema,
    /// A cross-file name searched for on the configured paths and genuinely
    /// absent — the index was present, it looked, and no file supplies the
    /// name. Distinct from [`Self::External`] because the answer is a fact
    /// about the workspace rather than a missing capability, and it is the
    /// **only** cross-file reason `undefined-symbol` reports.
    AbsentFromWorkspace,
    /// A cross-file name that exists but cannot be used from here.
    ///
    /// Three situations, one answer, because a consumer's question — "may I tell
    /// the user this name does not exist?" — has the same answer for all three:
    /// an inherited member the class declares but does not expose here
    /// (`PRIVATE`, or `PROTECTED` from outside the chain); a member lookup that
    /// came up empty against a class the index *did* answer for; and a file that
    /// was located but could not be read or parsed. One local case shares it:
    /// an unqualified field name that two records in scope both have. ABL
    /// rejects it as ambiguous, and the resolver does not pick one.
    ///
    /// Split out of the reason that became [`Self::AbsentFromWorkspace`], which
    /// named all of these plus the genuine misses. That was harmless while every
    /// rule skip-listed the lot; once `undefined-symbol` began reporting an
    /// absent name, a rule firing on the reason would have rendered "no such
    /// symbol" — the one claim these three cases make false. "Declared but not
    /// accessible from here" belongs to an access-check rule that does not exist
    /// yet, and blaming the user for a gap in oxabl's own parser would be worse
    /// than silence.
    PresentButUnusable,
    /// A cross-file name that cannot be known statically — a runtime-computed
    /// target, so no amount of indexing would resolve it. Separated from
    /// [`Self::AbsentFromWorkspace`] so a rule can report the absent name
    /// without ever reporting the unknowable one.
    Unknowable,
}

/// Outcome of [`ResolveWalker::find_bare_field`].
enum FoundField {
    /// The one record that has the field. `None` for the record that an earlier
    /// statement put in scope.
    Unique(Option<RecordSource>, FieldHit),
    Ambiguous,
    Unknown,
    Absent,
}

/// Outcome of [`ResolveWalker::resolve_bare_block_field`].
enum BareField {
    /// Exactly one record at the nearest level has the field.
    Field(SymbolId),
    /// Two or more records at that level have it.
    Ambiguous,
    /// A buffer whose table is unknown may have it too.
    Unknown,
    /// No record in scope has it.
    Absent,
}

/// A field found in a record: a temp-table's declared `FIELD`, or a schema
/// field with its type.
#[derive(Clone)]
enum FieldHit {
    Declared(SymbolId),
    Schema(TableId, ResolvedType),
}

/// Whether the last segment of a `RUN` target carries an extension. The last
/// segment only, so a dotted *package*-looking directory is not mistaken for one.
fn has_run_extension(raw: &str) -> bool {
    raw.rsplit(['/', '\\'])
        .next()
        .is_some_and(|last| last.contains('.'))
}

/// Whether a `RUN` target climbs out of its own directory with a leading `..`.
/// It is relative to a directory the workspace search paths do not cover, so a
/// miss proves nothing.
fn climbs_out(raw: &str) -> bool {
    let mut rest = raw;
    while let Some(tail) = rest.strip_prefix("./").or_else(|| rest.strip_prefix(".\\")) {
        rest = tail;
    }
    rest.starts_with("../") || rest.starts_with("..\\")
}

/// Whether a literal `RUN` target that no search path supplies is reported as
/// an undefined symbol: it names a file (it has an extension) and does not climb
/// out of the search paths. Any other miss is inconclusive for that rule.
pub fn run_miss_is_reported(raw: &str) -> bool {
    has_run_extension(raw) && !climbs_out(raw)
}

/// Whether a literal `RUN` target starts with `..`, so it is relative to a
/// directory the search paths do not cover and no miss proves anything.
pub fn run_target_climbs_out(raw: &str) -> bool {
    climbs_out(raw)
}

/// A `RUN` target that is a single name: no extension and no path separator.
fn is_bare_run_name(raw: &str) -> bool {
    !raw.contains(['/', '\\']) && !has_run_extension(raw)
}

// ---------------------------------------------------------------------------
// Entry point
// ---------------------------------------------------------------------------

/// Run the declare pass over `program` and return the populated scope tree,
/// symbol table, any declaration-level diagnostics, and the `SchemaRevision`
/// observed at declare time. The revision is handed to [`resolve_pass`] as a
/// staleness tripwire: `Symbol::table_id` values minted during declare are
/// only valid under the same schema revision.
pub fn declare_pass(
    program: StmtList,
    ctx: &AnalysisContext,
) -> (ScopeTree, SymbolTable, Vec<Diagnostic>, SchemaRevision) {
    let mut walker = Walker::new(ctx, program.len());
    walker.walk_block(program, ScopeId::ROOT);
    let declare_revision = ctx.schema.revision();
    (
        walker.tree,
        walker.symbols,
        walker.diagnostics,
        declare_revision,
    )
}

// ---------------------------------------------------------------------------
// Walker state
// ---------------------------------------------------------------------------

/// The `&IF` statement and arm index a declaration sits in, outermost first.
type ArmPath = Vec<(NodeId, u32)>;

/// Whether `method` is one of the two methods of an ABL or .NET class event
/// that take a handler.
fn is_event_subscription(method: &str) -> bool {
    method.eq_ignore_ascii_case("subscribe") || method.eq_ignore_ascii_case("unsubscribe")
}

/// True for a lock or wait option word, at any length the language accepts.
/// `word` is in lower case.
fn is_lock_option(word: &str) -> bool {
    let abbreviates = |full: &str, least: &str| word.len() >= least.len() && full.starts_with(word);
    matches!(word, "no-lock" | "no-wait")
        || abbreviates("share-lock", "share")
        || abbreviates("exclusive-lock", "exclusive")
}

/// Whether `stmt` itself writes the name of a `kind` symbol, so that the name
/// is judged by `SEM0005`. `member` says that the scope is a class body.
fn defines_name(stmt: &StatementKind, kind: SymbolKind, flags: SymbolFlags, member: bool) -> bool {
    // A symbol that only refers to a name has no statement of its own here.
    match stmt {
        StatementKind::VariableDeclaration { .. } => kind == SymbolKind::Variable && !member,
        StatementKind::DefineParameter { .. } => {
            matches!(kind, SymbolKind::Parameter | SymbolKind::Buffer)
                && !flags.contains(SymbolFlags::PARAM_TABLE_LIKE)
        }
        StatementKind::DefineFrame { .. } => kind == SymbolKind::Frame,
        StatementKind::DefineTempTable { .. }
        | StatementKind::DefineBuffer { .. }
        | StatementKind::DefineStream { .. }
        | StatementKind::DefineWidget { .. }
        | StatementKind::DefineEvent { .. }
        | StatementKind::DefineDataset { .. }
        | StatementKind::DefineDataSource { .. }
        | StatementKind::Function { .. } => true,
        _ => false,
    }
}

/// Whether two arm paths sit in different arms of one `&IF`, so only one of
/// them compiles.
fn exclusive(a: &ArmPath, b: &ArmPath) -> bool {
    a.iter().any(|(pif, arm)| {
        b.iter()
            .any(|(other, other_arm)| other == pif && other_arm != arm)
    })
}

struct Walker<'a> {
    ctx: &'a AnalysisContext<'a>,
    tree: ScopeTree,
    symbols: SymbolTable,
    diagnostics: Vec<Diagnostic>,
    /// Arms of the `&IF` statements being walked.
    arm_path: ArmPath,
    /// Arm path of each symbol declared inside an `&IF` arm.
    decl_arms: FxHashMap<SymbolId, ArmPath>,
    /// The kind of each `TABLE FOR` / `DATASET FOR` parameter, and the arm
    /// path of each direction it was given (also a `DATASET FOR` that names a
    /// dataset of the scope), so a direction repeated where both can compile
    /// still reports a duplicate.
    table_params: FxHashMap<SymbolId, (HandleParamKind, Vec<(u32, ArmPath)>)>,
}

/// Cached outcome of looking up an undeclared `NameId` in the scope tree's
/// `FoldedNames` table during the resolve pass.
#[derive(Clone, Copy)]
enum CachedPoolLookup {
    Unset,
    Absent,
    Found(FoldedNameId),
}

#[derive(Default)]
struct ResolveNameCacheInner {
    /// Lookup results for pool names that were not declared by `declare_pass`
    /// (system handles, different-case references, or undeclared names).
    by_name: Vec<CachedPoolLookup>,
    /// Folded atom per `NameId::index()`, covering declared names, system
    /// handles, and undeclared names (schema fields, tables, classes) alike.
    atoms: Vec<Option<OxablAtom>>,
}

/// Lazily allocated per-pass caches for [`ResolveWalker`]: folded-name lookups
/// for undeclared `NameId`s, and folded atoms keyed by `NameId`.
///
/// One word, boxed on first use: a file whose references all hit declared
/// `NameId`s and need no atom pays no allocation, and `ResolveWalker` stays in
/// its pinned size.
#[derive(Default)]
struct ResolveNameCache(std::cell::OnceCell<Box<std::cell::RefCell<ResolveNameCacheInner>>>);

impl ResolveNameCache {
    #[inline(never)]
    fn lookup_pool_name(
        &self,
        names: &FoldedNames,
        pool: &oxabl_ast::NamePool,
        name: oxabl_ast::NameId,
    ) -> Option<FoldedNameId> {
        if name == oxabl_ast::NameId::DUMMY {
            return None;
        }
        let idx = name.index();
        let cell = self.0.get_or_init(Box::default);
        let mut inner = cell.borrow_mut();
        match inner.by_name.get(idx).copied() {
            Some(CachedPoolLookup::Found(id)) => return Some(id),
            Some(CachedPoolLookup::Absent) => return None,
            Some(CachedPoolLookup::Unset) | None => {}
        }
        let found = names.lookup(pool.get(name));
        if idx >= inner.by_name.len() {
            let new_len = pool.len().min(64).max(idx + 1);
            inner.by_name.resize(new_len, CachedPoolLookup::Unset);
        }
        inner.by_name[idx] = match found {
            Some(id) => CachedPoolLookup::Found(id),
            None => CachedPoolLookup::Absent,
        };
        found
    }

    fn atom_of(
        &self,
        names: &FoldedNames,
        pool: &oxabl_ast::NamePool,
        name: oxabl_ast::NameId,
        folded: Option<FoldedNameId>,
    ) -> OxablAtom {
        if name == oxabl_ast::NameId::DUMMY {
            return OxablAtom::from("");
        }
        // On tiny files (<= 32 pool names), allocating and dropping a per-pass
        // atom vector costs more than folding directly (inline for <= 7 bytes,
        // thread-local cache above that).
        if pool.len() <= 32 {
            return match folded {
                Some(fid) => builtins::system_handle_atom(names, fid)
                    .unwrap_or_else(|| atom_from_folded(names.text(fid))),
                None => fold_atom(pool.get(name)),
            };
        }
        let idx = name.index();
        let cell = self.0.get_or_init(Box::default);
        let mut inner = cell.borrow_mut();
        if idx >= inner.atoms.len() {
            // Sized once for the whole pool: the names of a file are asked in no order, and a
            // table grown to each higher id reallocates on the way.
            inner.atoms.resize(pool.len().max(idx + 1), None);
        }
        inner.atoms[idx]
            .get_or_insert_with(|| match folded {
                Some(fid) => builtins::system_handle_atom(names, fid)
                    .unwrap_or_else(|| atom_from_folded(names.text(fid))),
                None => fold_atom(pool.get(name)),
            })
            .clone()
    }
}

impl<'a> Walker<'a> {
    fn new(ctx: &'a AnalysisContext<'a>, top_level_stmts: usize) -> Self {
        let mut tree = ScopeTree::new();
        let mut symbols = SymbolTable::new();
        builtins::seed(&mut tree, &mut symbols);
        // Large files with many top-level procedures/declarations otherwise
        // rehash ScopeTree::children repeatedly during the walk.
        if top_level_stmts >= 64 {
            tree.reserve_for_large_program(top_level_stmts);
        }
        Walker {
            ctx,
            tree,
            symbols,
            diagnostics: Vec::new(),
            arm_path: Vec::new(),
            decl_arms: FxHashMap::default(),
            table_params: FxHashMap::default(),
        }
    }

    /// Look up the folded id of `id` without interning it. Returns `None` when
    /// no declared name or system handle folds to it, so it cannot be bound.
    #[inline]
    fn lookup_fid(&self, id: &Identifier) -> Option<FoldedNameId> {
        let names = self.tree.names();
        names
            .try_id_of(id.name)
            .or_else(|| names.lookup(self.ctx.pools.ident(*id)))
    }

    /// Fold and intern a declared identifier's name into the scope tree's table.
    /// Also reports whether `raw` is known to be already ASCII-lowercased.
    #[inline]
    fn declare_fid(&mut self, id: &Identifier, raw: &str) -> (FoldedNameId, bool) {
        let pool = &self.ctx.pools.names;
        self.tree.names_mut().intern_pool_str(pool, id.name, raw)
    }

    /// The text a scope that `stmt` owns covers: the statement, or up to the
    /// end of the text when the end of the text closed it.
    fn scope_span(&self, stmt: &Statement) -> VirtualSpan {
        let end = if self.ctx.unclosed_blocks.contains(&stmt.id) {
            u32::MAX
        } else {
            stmt.span.end
        };
        VirtualSpan::new(stmt.span.start, end)
    }

    /// The text of the `GET` and of the `SET` accessor of the property `stmt`,
    /// as the parser found them, so the two scopes do not overlap. When the
    /// end of the text closed the property, its last accessor runs to the end
    /// of the text. An accessor with no span covers the whole statement.
    fn accessor_spans(
        &self,
        stmt: &Statement,
        get_span: Option<Span>,
        set_span: Option<Span>,
    ) -> (VirtualSpan, VirtualSpan) {
        let whole = self.scope_span(stmt);
        let unclosed = whole.end == u32::MAX;
        let span = |found: Option<Span>, last: bool| match found {
            Some(span) if unclosed && last => VirtualSpan::new(span.start, u32::MAX),
            Some(span) => VirtualSpan::new(span.start, span.end),
            None => whole,
        };
        (span(get_span, set_span.is_none()), span(set_span, true))
    }

    /// Whether `prior` and a declaration made now sit in different arms of one
    /// `&IF`. Only one such arm is compiled, so they cannot collide.
    fn in_exclusive_arm(&self, prior: SymbolId) -> bool {
        self.decl_arms
            .get(&prior)
            .is_some_and(|prior_path| exclusive(prior_path, &self.arm_path))
    }

    fn walk_block(&mut self, stmts: StmtList, scope: ScopeId) {
        let pools = self.ctx.pools;
        for stmt in pools.stmt_iter(stmts) {
            self.ctx.index.checkpoint();
            self.walk_statement(stmt, scope);
        }
    }

    fn walk_statement(&mut self, stmt: &Statement, scope: ScopeId) {
        match &stmt.kind {
            // ---- Variables ------------------------------------------------
            StatementKind::VariableDeclaration {
                name,
                type_source,
                extent,
                is_new_shared,
                is_shared,
                is_new_global_shared,
                is_static,
                ..
            } => {
                let flags = shared_flags(*is_shared, *is_new_shared, *is_new_global_shared)
                    | flag_if(*is_static, SymbolFlags::STATIC);
                self.declare_variable(stmt, scope, name, type_source, *extent, flags);
            }

            // ---- Parameters (DEFINE [IN|OUT|IN-OUT] PARAMETER ...) --------
            StatementKind::DefineParameter {
                direction,
                param_type,
            } => self.declare_parameter(stmt, scope, *direction, param_type),

            // ---- Streams / Frames / Events --------------------------------
            StatementKind::DefineStream { name } => {
                let routine = self.tree.var_binding_scope(scope);
                // The compiler accepts a stream defined twice in one scope, as
                // when the file and an include both define it.
                if self
                    .lookup_fid(name)
                    .and_then(|folded| self.tree.get(routine).get_in(NamespaceId::Streams, folded))
                    .is_none()
                {
                    self.declare_simple(
                        stmt,
                        routine,
                        name,
                        NamespaceId::Streams,
                        SymbolKind::Stream,
                    );
                }
            }
            StatementKind::DefineFrame { name, fields, .. } => {
                let routine = self.tree.var_binding_scope(scope);
                self.declare_simple(stmt, routine, name, NamespaceId::Frames, SymbolKind::Frame);
                self.declare_frame_fields(stmt, scope, fields);
            }
            StatementKind::Form { fields, .. } => self.declare_frame_fields(stmt, scope, fields),
            StatementKind::Update { fields, .. }
            | StatementKind::Set { fields, .. }
            | StatementKind::PromptFor { fields, .. } => {
                self.declare_frame_fields(stmt, scope, fields)
            }
            StatementKind::Message { fields, .. } => self.declare_frame_fields(stmt, scope, fields),
            StatementKind::DefineWidget { name } => {
                let routine = self.tree.var_binding_scope(scope);
                self.declare_simple(stmt, routine, name, NamespaceId::Values, SymbolKind::Widget);
            }
            StatementKind::DefineEvent {
                access,
                is_static,
                is_abstract,
                is_override,
                name,
                delegate,
                parameters,
            } => {
                if delegate.is_some() {
                    self.symbols.mark_has_class_typed_decl();
                }
                let flags = access_flag(*access)
                    | flag_if(*is_static, SymbolFlags::STATIC)
                    | flag_if(*is_abstract, SymbolFlags::ABSTRACT)
                    | flag_if(*is_override, SymbolFlags::OVERRIDE);
                self.declare(
                    stmt,
                    scope,
                    name,
                    NamespaceId::Events,
                    SymbolKind::Event,
                    None,
                    flags,
                    None,
                );
                let event_scope =
                    self.tree
                        .push(ScopeKind::Method, scope, stmt.id, self.scope_span(stmt));
                self.walk_block(*parameters, event_scope);
            }

            // ---- Property -------------------------------------------------
            StatementKind::Property(def) => {
                let oxabl_ast::PropertyDef {
                    access,
                    is_static,
                    is_abstract: _,
                    name,
                    data_type,
                    extent,
                    no_undo,
                    get_body,
                    set_body,
                    get_parameters,
                    set_parameters,
                    get_span,
                    set_span,
                } = &**def;
                let flags = access_flag(*access)
                    | flag_if(*is_static, SymbolFlags::STATIC)
                    | flag_if(*no_undo, SymbolFlags::NO_UNDO);
                if extent.is_none() && data_type.class_name().is_some() {
                    self.symbols.mark_has_class_typed_decl();
                }
                self.declare(
                    stmt,
                    scope,
                    name,
                    NamespaceId::Values,
                    SymbolKind::Property,
                    Some(ResolvedType::from_declared(data_type, *extent)),
                    flags,
                    None,
                );
                let (get_span, set_span) = self.accessor_spans(stmt, *get_span, *set_span);
                if let Some(body) = get_body {
                    let getter = self
                        .tree
                        .push(ScopeKind::PropertyGet, scope, stmt.id, get_span);
                    self.walk_block(*get_parameters, getter);
                    self.walk_block(*body, getter);
                }
                if let Some(body) = set_body {
                    let setter = self
                        .tree
                        .push(ScopeKind::PropertySet, scope, stmt.id, set_span);
                    // SET (INPUT pv AS TYPE) parameters bind in the setter scope
                    // so the body can reference them (#58 item B).
                    self.walk_block(*set_parameters, setter);
                    self.walk_block(*body, setter);
                } else if !set_parameters.is_empty() {
                    // Defensive: params without a body still get a scope.
                    let setter = self
                        .tree
                        .push(ScopeKind::PropertySet, scope, stmt.id, set_span);
                    self.walk_block(*set_parameters, setter);
                }
            }

            // ---- Temp-table -----------------------------------------------
            StatementKind::DefineTempTable(def) => {
                let oxabl_ast::TempTableDef {
                    name,
                    fields,
                    like_table,
                    is_new_shared,
                    is_shared,
                    is_new_global_shared,
                    ..
                } = &**def;
                let flags = shared_flags(*is_shared, *is_new_shared, *is_new_global_shared);
                let like = like_table
                    .as_ref()
                    .and_then(|t| self.like_source_of(t, scope));
                let routine = self.tree.var_binding_scope(scope);
                let unresolved = like_table.is_some() && like.is_none();
                let not_known = unresolved
                    && like_table
                        .as_ref()
                        .is_some_and(|table| self.table_is_not_known(table));
                let declared = self.declare_temp_table(stmt, routine, name, fields, like, flags);
                if let (Some(sym), true) = (declared, unresolved) {
                    self.symbols.record_unlinked(sym);
                    if not_known {
                        self.symbols.record_not_known(sym);
                    }
                }
            }

            // ---- Buffer ---------------------------------------------------
            // Inlined rather than via `declare_simple` so the shared-mode flags
            // reach the symbol; `declare_simple` stays flag-less for its
            // Stream/Frame callers.
            StatementKind::DefineBuffer {
                name,
                target,
                is_new_shared,
                is_shared,
                is_new_global_shared,
                ..
            } => {
                // Link the buffer to the record it reads, so the resolve pass
                // can validate and type field accesses through it.
                let source = match target {
                    BufferTarget::Table(table) => self.record_source_of(table, scope),
                    BufferTarget::TempTable(table) => self
                        .record_source_of(table, scope)
                        .filter(|s| matches!(s, RecordSource::TempTable(_))),
                };
                let flags = shared_flags(*is_shared, *is_new_shared, *is_new_global_shared);
                let routine = self.tree.var_binding_scope(scope);
                self.declare_buffer(stmt, routine, name, flags, source);
            }

            // ---- Dataset / Data-source ------------------------------------
            StatementKind::DefineDataset(def) => {
                let oxabl_ast::DatasetDef {
                    name,
                    is_shared,
                    is_new_shared,
                    is_new_global_shared,
                    ..
                } = &**def;
                let flags = shared_flags(*is_shared, *is_new_shared, *is_new_global_shared);
                self.declare(
                    stmt,
                    self.tree.var_binding_scope(scope),
                    name,
                    NamespaceId::Values,
                    SymbolKind::Dataset,
                    None,
                    flags,
                    None,
                );
            }
            StatementKind::DefineDataSource { name, .. } => {
                self.declare(
                    stmt,
                    self.tree.var_binding_scope(scope),
                    name,
                    NamespaceId::Values,
                    SymbolKind::DataSource,
                    None,
                    SymbolFlags::empty(),
                    None,
                );
            }

            // ---- Procedure / Function -------------------------------------
            StatementKind::Procedure {
                name,
                body,
                is_prototype,
                ..
            } => {
                // The routine is the external procedure's, also when the
                // statement sits in a block. The body scope stays a child of
                // `scope`, where the resolve pass looks for it.
                self.declare(
                    stmt,
                    self.tree.var_binding_scope(scope),
                    name,
                    NamespaceId::Procedures,
                    SymbolKind::Procedure,
                    None,
                    if *is_prototype {
                        SymbolFlags::PROTOTYPE
                    } else {
                        SymbolFlags::empty()
                    },
                    None,
                );
                let proc_scope =
                    self.tree
                        .push(ScopeKind::Procedure, scope, stmt.id, self.scope_span(stmt));
                self.walk_block(*body, proc_scope);
            }
            StatementKind::Function {
                name,
                return_type,
                body,
                prototype_parameters,
            } => {
                // Empty body marks FORWARD / IN … / MAP TO prototypes (#69).
                // Full definitions (incl. signature params from #68) have
                // non-empty bodies and clear PROTOTYPE on merge.
                let flags = if body.is_empty() {
                    SymbolFlags::PROTOTYPE
                } else {
                    SymbolFlags::empty()
                };
                if return_type.class_name().is_some() {
                    self.symbols.mark_has_class_typed_decl();
                }
                // Bound like a `PROCEDURE`: to the routine, not the block.
                let function = self.declare(
                    stmt,
                    self.tree.var_binding_scope(scope),
                    name,
                    NamespaceId::Functions,
                    SymbolKind::Function,
                    Some(ResolvedType::from_data_type(return_type)),
                    flags,
                    None,
                );
                let parameters = if body.is_empty() {
                    *prototype_parameters
                } else {
                    *body
                };
                if let Some(function) = function {
                    self.record_write_back_function(function, parameters);
                }
                let fn_scope =
                    self.tree
                        .push(ScopeKind::Function, scope, stmt.id, self.scope_span(stmt));
                self.walk_block(*body, fn_scope);
            }

            // ---- Class / Method / Constructor / Destructor / Interface ----
            StatementKind::Class {
                name,
                inherits,
                implements,
                is_abstract,
                is_final,
                body,
                ..
            } => {
                let flags = flag_if(*is_abstract, SymbolFlags::ABSTRACT)
                    | flag_if(*is_final, SymbolFlags::FINAL);
                let sym = self.declare(
                    stmt,
                    scope,
                    name,
                    NamespaceId::Types,
                    SymbolKind::Class,
                    None,
                    flags,
                    None,
                );
                // The header's supertype names, kept rather than dropped: the
                // resolve pass needs them to walk the chain, and their spans are
                // the only thing a later diagnostic about an unresolvable parent
                // could point at.
                let pools = self.ctx.pools;
                self.record_supertypes(
                    sym,
                    inherits.as_ref().map(|id| supertype_ref(id, pools)),
                    implements
                        .iter()
                        .map(|id| supertype_ref(id, pools))
                        .collect(),
                );
                let class_scope =
                    self.tree
                        .push(ScopeKind::Class, scope, stmt.id, self.scope_span(stmt));
                self.walk_block(*body, class_scope);
            }
            StatementKind::Interface {
                name,
                inherits,
                body,
                ..
            } => {
                let sym = self.declare(
                    stmt,
                    scope,
                    name,
                    NamespaceId::Types,
                    SymbolKind::Interface,
                    None,
                    SymbolFlags::empty(),
                    None,
                );
                // An interface extends a *list* of interfaces, so its supertypes
                // go to `implements` — see [`Supertypes`] for why that loses
                // nothing.
                let pools = self.ctx.pools;
                self.record_supertypes(
                    sym,
                    None,
                    inherits.iter().map(|id| supertype_ref(id, pools)).collect(),
                );
                let iface_scope =
                    self.tree
                        .push(ScopeKind::Interface, scope, stmt.id, self.scope_span(stmt));
                self.walk_block(*body, iface_scope);
            }
            StatementKind::Method {
                access,
                is_static,
                is_abstract,
                is_override,
                is_final: _,
                return_type,
                extent,
                name,
                parameters,
                body,
            } => {
                let flags = access_flag(*access)
                    | flag_if(*is_static, SymbolFlags::STATIC)
                    | flag_if(*is_abstract, SymbolFlags::ABSTRACT)
                    | flag_if(*is_override, SymbolFlags::OVERRIDE);
                let ret = return_type.as_ref().map(|dt| {
                    if extent.is_none() && dt.class_name().is_some() {
                        self.symbols.mark_has_class_typed_decl();
                    }
                    ResolvedType::from_declared(dt, *extent)
                });
                self.declare_method(stmt, scope, name, *parameters, ret, flags);
                let method_scope =
                    self.tree
                        .push(ScopeKind::Method, scope, stmt.id, self.scope_span(stmt));
                self.walk_block(*parameters, method_scope);
                self.walk_block(*body, method_scope);
            }
            StatementKind::Constructor {
                access,
                is_static,
                parameters,
                body,
            } => {
                if *is_static {
                    self.symbols.record_static_constructor(stmt.id);
                }
                let cs = self.tree.push(
                    ScopeKind::Constructor,
                    scope,
                    stmt.id,
                    self.scope_span(stmt),
                );
                let _ = access;
                self.walk_block(*parameters, cs);
                self.walk_block(*body, cs);
            }
            StatementKind::Destructor { body } => {
                let ds =
                    self.tree
                        .push(ScopeKind::Destructor, scope, stmt.id, self.scope_span(stmt));
                self.walk_block(*body, ds);
            }

            // ---- CATCH / FINALLY -----------------------------------------
            StatementKind::Catch {
                error_var,
                error_type: _,
                body,
            } => {
                let cs = self
                    .tree
                    .push(ScopeKind::Catch, scope, stmt.id, self.scope_span(stmt));
                // v1: record the error variable as a local. Type carries
                // its declared class name as an opaque string; Phase 4a
                // resolves it into the types namespace.
                self.declare(
                    stmt,
                    cs,
                    error_var,
                    NamespaceId::Values,
                    SymbolKind::Variable,
                    Some(ResolvedType::Unknown),
                    SymbolFlags::CATCH_VARIABLE,
                    None,
                );
                self.symbols.mark_has_class_typed_decl();
                self.walk_block(*body, cs);
            }
            StatementKind::Finally { body } => {
                let fs = self
                    .tree
                    .push(ScopeKind::Finally, scope, stmt.id, self.scope_span(stmt));
                self.walk_block(*body, fs);
            }

            // ---- Block-introducing statements ----------------------------
            StatementKind::Do { loop_var, body, .. } => {
                let bs = self
                    .tree
                    .push(ScopeKind::Block, scope, stmt.id, self.scope_span(stmt));
                if let Some(id) = loop_var {
                    // A DO counter references an existing variable — ABL never
                    // implicitly declares it. Only mint a block-scoped counter
                    // when nothing by that name already resolves in an
                    // enclosing scope; otherwise the reference pass binds the
                    // counter to that outer symbol (bumping its use), so
                    // declaring a shadow here would leave the real variable
                    // looking unused (false LINT0002).
                    if self
                        .lookup_fid(id)
                        .and_then(|folded| self.tree.resolve(scope, NamespaceId::Values, folded))
                        .is_none()
                    {
                        self.declare(
                            stmt,
                            bs,
                            id,
                            NamespaceId::Values,
                            SymbolKind::Variable,
                            Some(ResolvedType::Primitive(crate::PrimitiveTy::Integer)),
                            SymbolFlags::empty(),
                            None,
                        );
                    }
                }
                self.walk_block(*body, bs);
            }
            StatementKind::Repeat { body, .. } => {
                let bs = self
                    .tree
                    .push(ScopeKind::Block, scope, stmt.id, self.scope_span(stmt));
                self.walk_block(*body, bs);
            }
            StatementKind::ForEach { buffer, body, .. } => {
                let bs = self
                    .tree
                    .push(ScopeKind::Block, scope, stmt.id, self.scope_span(stmt));
                // The record phrase names a *buffer*. A buffer of that name
                // already in scope (`DEFINE BUFFER`, a parameter buffer, a
                // temp-table's default buffer, an enclosing FOR EACH) is the one
                // read, whatever table shares its name; FOR EACH only scopes it
                // to this block, so bind that same symbol here. Only a name no
                // buffer answers to is a schema table's default buffer, which is
                // minted at block scope.
                let in_scope = self.lookup_fid(buffer).and_then(|folded| {
                    self.tree
                        .resolve(scope, NamespaceId::Buffers, folded)
                        .map(|sym| (folded, sym))
                });
                let in_scope = in_scope.or_else(|| {
                    let written = self.ctx.pools.ident(*buffer);
                    let declared = (&self.tree, &self.symbols);
                    let sym = qualified_record(self.ctx.schema, declared, written, scope)?;
                    let folded = self.tree.names().lookup(&self.symbols.get(sym).name)?;
                    Some((folded, sym))
                });
                if let Some((folded, existing)) = in_scope {
                    self.tree
                        .get_mut(bs)
                        .bind(NamespaceId::Buffers, folded, existing);
                } else {
                    let table_id = self.schema_table_id(buffer, bs);
                    self.declare(
                        stmt,
                        bs,
                        buffer,
                        NamespaceId::Buffers,
                        SymbolKind::Buffer,
                        None,
                        table_id.map_or(SymbolFlags::empty(), |_| SymbolFlags::DEFAULT_RECORD),
                        table_id,
                    );
                }
                self.walk_block(*body, bs);
            }
            StatementKind::Block(body) | StatementKind::VariableDeclarationList(body) => {
                self.walk_block(*body, scope);
            }
            StatementKind::If {
                then_branch,
                else_branch,
                ..
            } => {
                self.walk_statement(self.ctx.pools.stmt(*then_branch), scope);
                if let Some(eb) = else_branch {
                    self.walk_statement(self.ctx.pools.stmt(*eb), scope);
                }
            }
            StatementKind::Case {
                when_branches,
                otherwise,
                ..
            } => {
                for branch in when_branches {
                    self.walk_block(branch.body, scope);
                }
                if let Some(o) = otherwise {
                    self.walk_block(*o, scope);
                }
            }
            StatementKind::Label { body, .. } => {
                self.walk_statement(self.ctx.pools.stmt(*body), scope);
            }
            StatementKind::On { kind } => {
                use oxabl_ast::{OnAction, OnKind};
                match kind {
                    OnKind::UiEvent { action, .. } | OnKind::DbEvent { action, .. } => {
                        if let OnAction::Block(body) = action {
                            let ts = self.tree.push(
                                ScopeKind::Trigger,
                                scope,
                                stmt.id,
                                self.scope_span(stmt),
                            );
                            if let OnKind::DbEvent {
                                target,
                                referencing,
                                ..
                            } = kind
                            {
                                self.declare_trigger_buffers(stmt, ts, target, referencing);
                            }
                            self.walk_statement(self.ctx.pools.stmt(*body), ts);
                        }
                    }
                    OnKind::KeyRemap { .. } => {}
                }
            }
            // A widget create's TRIGGERS phrase: one scope for all its trigger bodies.
            StatementKind::Create {
                target: CreateTarget::Handle(create),
                ..
            } if !create.triggers.is_empty() => {
                let ts = self
                    .tree
                    .push(ScopeKind::Trigger, scope, stmt.id, self.scope_span(stmt));
                for trigger in &create.triggers {
                    if let oxabl_ast::OnAction::Block(body) = &trigger.action {
                        self.walk_statement(self.ctx.pools.stmt(*body), ts);
                    }
                }
            }
            StatementKind::TriggerProcedure(def) => {
                let oxabl_ast::TriggerProcedureDef {
                    target,
                    referencing,
                    new_value,
                    old_value_param,
                    ..
                } = &**def;
                for param in new_value.iter().chain(old_value_param) {
                    self.declare_trigger_value(stmt, scope, param);
                }
                // Opens an implicit trigger-procedure scope for the file
                // body that follows. Currently just records the scope
                // without lifting the subsequent statements into it —
                // parse-level ordering already nests them.
                let _ = self.tree.push(
                    ScopeKind::TriggerProcedure,
                    scope,
                    stmt.id,
                    self.scope_span(stmt),
                );
                self.declare_trigger_buffers(stmt, scope, target, referencing);
            }

            // ---- PreprocIf: walk both branches so declarations in either
            // branch are visible to the resolve pass. Ties into the plan's
            // PreprocIf invariant.
            StatementKind::PreprocIf(pif) => {
                let arms = std::iter::once(&pif.then_branch)
                    .chain(pif.elseif_branches.iter().map(|(_, branch)| branch))
                    .chain(pif.else_branch.as_ref());
                for (arm, branch) in (0u32..).zip(arms) {
                    self.arm_path.push((stmt.id, arm));
                    self.walk_block(*branch, scope);
                    self.arm_path.pop();
                }
            }

            // ---- Everything else: no declarations; nothing to walk. ------
            _ => {}
        }
    }

    // ------------------------------------------------------------------
    // Declaration helpers
    // ------------------------------------------------------------------

    fn declare_trigger_value(
        &mut self,
        stmt: &Statement,
        scope: ScopeId,
        param: &oxabl_ast::TriggerAssignParam,
    ) {
        let data_type = match &param.type_source {
            TypeSource::Explicit(dt) => {
                if dt.class_name().is_some() {
                    self.symbols.mark_has_class_typed_decl();
                }
                Some(ResolvedType::from_data_type(dt))
            }
            TypeSource::Like { .. } => None,
        };
        let flags = SymbolFlags::PARAM_INPUT
            | SymbolFlags::TRIGGER_VALUE
            | flag_if(param.no_undo, SymbolFlags::NO_UNDO);
        let routine = self.tree.var_binding_scope(scope);
        self.declare(
            stmt,
            routine,
            &param.name,
            NamespaceId::Values,
            SymbolKind::Parameter,
            data_type,
            flags,
            None,
        );
    }

    /// `NEW BUFFER n` and `OLD BUFFER n` are buffers of the target table. A target
    /// that does not resolve declares neither, so a use of one still reports the
    /// unknown name.
    fn declare_trigger_buffers(
        &mut self,
        stmt: &Statement,
        scope: ScopeId,
        target: &Identifier,
        referencing: &oxabl_ast::TriggerReferencing,
    ) {
        let source = self.record_source_of(target, scope);
        let not_known = source.is_none() && self.table_is_not_known(target);
        if source.is_none() && !not_known {
            return;
        }
        for alias in [&referencing.new_buffer, &referencing.old_buffer]
            .into_iter()
            .flatten()
        {
            let buffer = self.declare_buffer(stmt, scope, alias, SymbolFlags::empty(), source);
            if let (Some(buffer), true) = (buffer, not_known) {
                self.symbols.record_not_known(buffer);
            }
        }
    }

    /// Whether `table`, which the declare pass linked to nothing, names a table
    /// of one of two or more databases.
    fn table_is_not_known(&self, table: &Identifier) -> bool {
        self.ctx.schema.is_multi()
            && could_name_a_table(self.ctx.schema, self.ctx.pools.ident(*table))
    }

    fn declare_variable(
        &mut self,
        stmt: &Statement,
        scope: ScopeId,
        name: &Identifier,
        type_source: &TypeSource,
        extent: Option<u32>,
        flags: SymbolFlags,
    ) {
        // BLOB / CLOB rejection per plan §Type system.
        if let TypeSource::Explicit(dt) = type_source
            && matches!(dt, DataType::Blob | DataType::Clob)
        {
            let span = identifier_span(name);
            let label = match dt {
                DataType::Blob => "BLOB",
                DataType::Clob => "CLOB",
                _ => unreachable!(),
            };
            self.diagnostics.push(Diagnostic::error(
                diagnostics::SEM0003,
                format!(
                    "{label} requires a TEMP-TABLE or database field; not permitted on a local variable"
                ),
                resolve_span(self.ctx, span),
            ));
            // Declare anyway so downstream passes don't re-flag it.
        }

        let data_type = match type_source {
            TypeSource::Explicit(dt) => {
                if dt.class_name().is_some() {
                    self.symbols.mark_has_class_typed_decl();
                }
                Some(wrap_extent(ResolvedType::from_data_type(dt), extent))
            }
            TypeSource::Like { .. } => None,
        };
        // ABL scopes a `DEFINE VARIABLE` to its enclosing routine, not to the
        // `DO`/`FOR`/`REPEAT`/`CATCH`/`FINALLY` block it happens to sit in.
        // Bind (and duplicate-check) against that routine scope so a variable
        // defined inside a block is visible throughout the routine — matching
        // the language and avoiding a false `undefined-symbol` when it is used
        // after the block closes.
        let block_scope = scope;
        let scope = self.tree.var_binding_scope(scope);
        let sym = self.declare(
            stmt,
            scope,
            name,
            NamespaceId::Values,
            SymbolKind::Variable,
            data_type,
            flags,
            None,
        );
        // When the definition was hoisted out of a block, remember the block
        // it sat in so the `block-var-used-outside` lint (LINT0005) can flag
        // reads from outside that block — where the variable may still hold
        // its default value because the block never executed.
        if block_scope != scope
            && let Some(id) = sym
        {
            self.symbols.record_block_defined(id, block_scope);
        }
    }

    /// Declare the variables that `name AS type` / `name LIKE field` frame
    /// items define, scoped like `DEFINE VARIABLE`. An item whose name already
    /// names a variable in scope uses that variable rather than declaring one,
    /// as the same field in a second frame does.
    fn declare_frame_fields(&mut self, stmt: &Statement, scope: ScopeId, fields: &[FrameField]) {
        for field in fields {
            if self
                .lookup_fid(&field.name)
                .and_then(|folded| self.tree.resolve(scope, NamespaceId::Values, folded))
                .is_some_and(|sym| self.symbols.get(sym).kind != SymbolKind::BuiltIn)
            {
                continue;
            }
            let flags = SymbolFlags::empty();
            self.declare_variable(stmt, scope, &field.name, &field.type_source, None, flags);
        }
    }

    fn declare_parameter(
        &mut self,
        stmt: &Statement,
        scope: ScopeId,
        direction: ParameterDirection,
        param_type: &ParameterType,
    ) {
        let dir_flag = match direction {
            ParameterDirection::Input => SymbolFlags::PARAM_INPUT,
            ParameterDirection::Output => SymbolFlags::PARAM_OUTPUT,
            ParameterDirection::InputOutput => SymbolFlags::PARAM_INPUT_OUT,
            ParameterDirection::Return => SymbolFlags::PARAM_RETURN,
        };
        // A parameter belongs to its routine, also when defined in a block.
        let routine = self.tree.var_binding_scope(scope);
        match param_type {
            ParameterType::Variable {
                name,
                type_source,
                no_undo,
                ..
            } => {
                let data_type = match type_source {
                    TypeSource::Explicit(dt) => {
                        if dt.class_name().is_some() {
                            self.symbols.mark_has_class_typed_decl();
                        }
                        Some(ResolvedType::from_data_type(dt))
                    }
                    TypeSource::Like { .. } => None,
                };
                let flags = dir_flag | flag_if(*no_undo, SymbolFlags::NO_UNDO);
                self.declare(
                    stmt,
                    routine,
                    name,
                    NamespaceId::Values,
                    SymbolKind::Parameter,
                    data_type,
                    flags,
                    None,
                );
            }
            ParameterType::Buffer { name, target } => {
                // `DEFINE PARAMETER BUFFER b FOR <table>` — link the backing
                // record like any other buffer-introducing site.
                let source = self.record_source_of(target, scope);
                self.declare_buffer(stmt, routine, name, dir_flag, source);
            }
            ParameterType::Handle { kind, name, .. } => {
                // All four handle-ish forms declare the same way — a `HANDLE`
                // parameter in `Values`. But the two `FOR` forms *name* a
                // temp-table / dataset, so their references resolve to that
                // declaration and never to this symbol; flag them so consumers
                // can tell them from the `*-HANDLE` forms, whose names really
                // are handle values. See `SymbolFlags::PARAM_TABLE_LIKE`.
                let table_like = matches!(kind, HandleParamKind::Table | HandleParamKind::Dataset);
                // `INPUT` and `OUTPUT TABLE FOR t` in one scope name the same
                // table twice, and `DATASET FOR ds` names the dataset `ds`:
                // neither declares a new name.
                if table_like && self.names_existing_table_or_dataset(scope, name, kind, dir_flag) {
                    return;
                }
                let id = self.declare(
                    stmt,
                    routine,
                    name,
                    NamespaceId::Values,
                    SymbolKind::Parameter,
                    Some(ResolvedType::Primitive(crate::PrimitiveTy::Handle)),
                    dir_flag | flag_if(table_like, SymbolFlags::PARAM_TABLE_LIKE),
                    None,
                );
                if let Some(id) = id.filter(|_| table_like) {
                    let dirs = vec![(dir_flag.bits(), self.arm_path.clone())];
                    self.table_params.insert(id, (*kind, dirs));
                }
            }
        }
    }

    /// True when a `TABLE FOR` / `DATASET FOR` parameter declares nothing:
    /// the scope holds the dataset it names, or a parameter of this name in
    /// another direction. That parameter then also carries the new direction.
    /// A direction already seen in an arm that can compile with this one, or
    /// a parameter of the other kind, is a real duplicate and is not absorbed.
    fn names_existing_table_or_dataset(
        &mut self,
        scope: ScopeId,
        name: &Identifier,
        kind: &HandleParamKind,
        dir_flag: SymbolFlags,
    ) -> bool {
        let Some(folded) = self.lookup_fid(name) else {
            return false;
        };
        let Some(prior) = self.tree.get(scope).get_in(NamespaceId::Values, folded) else {
            return false;
        };
        let sym = self.symbols.get(prior);
        let names_dataset = sym.kind == SymbolKind::Dataset && *kind == HandleParamKind::Dataset;
        if !names_dataset && !sym.flags.contains(SymbolFlags::PARAM_TABLE_LIKE) {
            return false;
        }
        let (prior_kind, dirs) = self
            .table_params
            .entry(prior)
            .or_insert_with(|| (*kind, Vec::new()));
        if *prior_kind != *kind {
            return false;
        }
        let repeated = dirs
            .iter()
            .any(|(dir, path)| *dir == dir_flag.bits() && !exclusive(path, &self.arm_path));
        if repeated {
            return false;
        }
        dirs.push((dir_flag.bits(), self.arm_path.clone()));
        if !names_dataset {
            self.symbols.get_mut(prior).flags |= dir_flag;
        }
        true
    }

    fn declare_temp_table(
        &mut self,
        stmt: &Statement,
        scope: ScopeId,
        name: &Identifier,
        fields: &[oxabl_ast::TempTableField],
        like: Option<RecordSource>,
        flags: SymbolFlags,
    ) -> Option<SymbolId> {
        let tt_sym = self.declare(
            stmt,
            scope,
            name,
            NamespaceId::Buffers,
            SymbolKind::TempTable,
            None,
            flags,
            // Temp-tables are file-local; no backing schema table.
            None,
        );
        // Fields bind in a scope of their own, nested under the enclosing
        // scope and owned by this temp-table's statement. This keeps each
        // temp-table's field namespace private: identically-named fields in
        // different temp-tables (extremely common — many tables share a
        // `code`/`qty`/`name` field) never collide, while a field declared
        // twice in the *same* temp-table still raises SEM0001 within this
        // scope. Namespace `Values` is a simplification for v1 — Phase 4a
        // will likely route field lookups through the temp-table symbol.
        let tt_sym = tt_sym?;
        let field_scope =
            self.tree
                .push(ScopeKind::TempTable, scope, stmt.id, self.scope_span(stmt));
        self.symbols.record_temp_table(tt_sym, field_scope, like);
        for field in fields {
            let data_type = match &field.type_source {
                TypeSource::Explicit(dt) => {
                    Some(wrap_extent(ResolvedType::from_data_type(dt), field.extent))
                }
                TypeSource::Like { .. } => None,
            };
            self.declare(
                stmt,
                field_scope,
                &field.name,
                NamespaceId::Values,
                SymbolKind::Field,
                data_type,
                SymbolFlags::empty(),
                None,
            );
        }
        Some(tt_sym)
    }

    fn declare_simple(
        &mut self,
        stmt: &Statement,
        scope: ScopeId,
        name: &Identifier,
        ns: NamespaceId,
        kind: SymbolKind,
    ) {
        self.declare(
            stmt,
            scope,
            name,
            ns,
            kind,
            None,
            SymbolFlags::empty(),
            None,
        );
    }

    /// Declare a `Buffer` symbol reading from `source`.
    fn declare_buffer(
        &mut self,
        stmt: &Statement,
        scope: ScopeId,
        name: &Identifier,
        flags: SymbolFlags,
        source: Option<RecordSource>,
    ) -> Option<SymbolId> {
        let table_id = match source {
            Some(RecordSource::Schema(tid)) => Some(tid),
            _ => None,
        };
        let sym = self.declare(
            stmt,
            scope,
            name,
            NamespaceId::Buffers,
            SymbolKind::Buffer,
            None,
            flags,
            table_id,
        );
        match (sym, source) {
            (Some(sym), Some(RecordSource::TempTable(tt))) => {
                self.symbols.record_buffer_for(sym, tt);
            }
            (Some(sym), None) => self.symbols.record_unlinked(sym),
            _ => {}
        }
        sym
    }

    /// The record a table name in a `FOR` / `LIKE` clause names: a temp-table
    /// visible from `scope` wins over a schema table of the same name, as in
    /// ABL. A buffer visible from `scope` names the record it reads.
    fn record_source_of(&self, table: &Identifier, scope: ScopeId) -> Option<RecordSource> {
        if let Some(folded) = self.lookup_fid(table)
            && let Some(sym) = self.tree.resolve(scope, NamespaceId::Buffers, folded)
        {
            match self.symbols.get(sym).kind {
                SymbolKind::TempTable => return Some(RecordSource::TempTable(sym)),
                SymbolKind::Buffer => {
                    if let Some(source) = self.symbols.record_source(sym) {
                        return Some(source);
                    }
                }
                _ => {}
            }
        }
        self.schema_table_id(table, scope).map(RecordSource::Schema)
    }

    /// [`Self::record_source_of`] for `DEFINE TEMP-TABLE ... LIKE`. With two or
    /// more databases it does not see a buffer: the compiler reads a table.
    fn like_source_of(&self, table: &Identifier, scope: ScopeId) -> Option<RecordSource> {
        if self.ctx.schema.is_multi()
            && let Some(folded) = self.lookup_fid(table)
            && let Some(sym) = self.tree.resolve(scope, NamespaceId::Buffers, folded)
            && self.symbols.get(sym).kind == SymbolKind::Buffer
        {
            return self.schema_table_id(table, scope).map(RecordSource::Schema);
        }
        self.record_source_of(table, scope)
    }

    /// Case-insensitive lookup of a table name or unique abbreviation in the
    /// application schema and built-in metaschema.
    ///
    /// A record phrase may qualify the table with the database it lives in —
    /// `sports.Customer`, `dictdb._file` — and the parser hands that through
    /// as one dotted identifier. The database part is stripped and the bare
    /// table name is what resolves; see [`strip_db_qualifier`].
    fn schema_table_id(&self, table: &Identifier, scope: ScopeId) -> Option<TableId> {
        let written = self.ctx.pools.ident(*table);
        let id = schema_table_named(self.ctx.schema, &fold_atom(written))?;
        // A buffer of the includer may bind the abbreviation to another table.
        let includer_decides = self.ctx.schema.is_multi()
            && self.ctx.source_context.is_include_fragment()
            && self.tree.var_binding_scope(scope) == ScopeId::ROOT
            && abbreviates(self.ctx.schema, written, id);
        (!includer_decides).then_some(id)
    }

    /// Core insertion routine. Returns the new `SymbolId` on success;
    /// returns `None` if a duplicate was suppressed (and emits `SEM0001`).
    /// `table_id` links `Buffer` / `TempTable` symbols to their backing
    /// schema table; every other kind passes `None`.
    #[allow(clippy::too_many_arguments)]
    fn declare(
        &mut self,
        stmt: &Statement,
        scope: ScopeId,
        name: &Identifier,
        ns: NamespaceId,
        kind: SymbolKind,
        data_type: Option<ResolvedType>,
        flags: SymbolFlags,
        table_id: Option<TableId>,
    ) -> Option<crate::SymbolId> {
        let raw_name = self.ctx.pools.ident(*name);
        let (folded, is_lower) = self.declare_fid(name, raw_name);
        let name_span = VirtualSpan::new(name.span.start, name.span.end);
        if defines_name(&stmt.kind, kind, flags, self.in_type_body(scope)) {
            self.report_reserved_name(raw_name, name_span);
        }

        // Duplicate check — same scope + same namespace only. Shadowing
        // across scope boundaries is legal. We check `Scope::get_in`
        // (this scope only) rather than `resolve` (walks parents).
        if let Some(prior) = self.tree.get(scope).get_in(ns, folded) {
            // Skip duplicate detection for built-ins seeded at the root —
            // re-declaring `session` or `error-status` is permitted in the
            // plan's v1 cut; Phase 4a may tighten this.
            let prior_kind = self.symbols.get(prior).kind;
            if prior_kind != SymbolKind::BuiltIn && self.in_exclusive_arm(prior) {
                // The first arm's declaration stands in for this one.
                return None;
            }
            // The compiler ignores a later variable or parameter of the name of a
            // `NEW GLOBAL SHARED` variable, which stays the one in use.
            if prior_kind == SymbolKind::Variable
                && matches!(kind, SymbolKind::Variable | SymbolKind::Parameter)
                && self
                    .symbols
                    .get(prior)
                    .flags
                    .contains(SymbolFlags::NEW_GLOBAL_SHARED)
            {
                return None;
            }
            if prior_kind != SymbolKind::BuiltIn {
                // FUNCTION prototype + definition reconciliation (#69).
                // Methods share SymbolKind::Function but never set PROTOTYPE,
                // so method duplicates still fall through to SEM0001.
                if kind == SymbolKind::Function
                    && prior_kind == SymbolKind::Function
                    && matches!(stmt.kind, StatementKind::Function { .. })
                    && let Some(id) =
                        self.try_merge_function_prototype(prior, stmt, name_span, data_type, flags)
                {
                    return Some(id);
                }
                let prior_span = self.symbols.get(prior).name_span;
                self.diagnostics.push(
                    Diagnostic::error(
                        diagnostics::SEM0001,
                        format!("`{raw_name}` is already declared in this scope"),
                        resolve_span(self.ctx, name_span),
                    )
                    .with_label(
                        resolve_span(self.ctx, prior_span),
                        "prior declaration here".into(),
                    ),
                );
                return None;
            }
        }

        let folded_str = if is_lower {
            raw_name
        } else {
            self.tree.names().text(folded)
        };
        let symbol = Symbol {
            name: atom_from_folded(folded_str),
            namespace: ns,
            kind,
            declared_in: scope,
            declaration: stmt.id,
            name_span,
            data_type,
            read_count: 0,
            write_count: 0,
            flags,
            table_id,
        };
        let id = self.symbols.insert(symbol);
        self.tree.get_mut(scope).bind(ns, folded, id);
        if !self.arm_path.is_empty() {
            self.decl_arms.insert(id, self.arm_path.clone());
        }
        Some(id)
    }

    fn in_type_body(&self, scope: ScopeId) -> bool {
        matches!(
            self.tree.get(scope).kind(),
            ScopeKind::Class | ScopeKind::Interface
        )
    }

    /// `SEM0005`. Silent where the word or its statement can be other text than
    /// the compiler reads.
    fn report_reserved_name(&mut self, name: &str, span: VirtualSpan) {
        if !oxabl_lexer::is_reserved_keyword(name)
            || self.ctx.parse_recovered
            || self.text_is_uncertain(span)
        {
            return;
        }
        self.diagnostics.push(Diagnostic::error(
            diagnostics::SEM0005,
            format!("`{name}` is a reserved word of ABL, so it cannot be a name"),
            resolve_span(self.ctx, span),
        ));
    }

    /// Whether the compiler can read other text than this at `span`.
    fn text_is_uncertain(&self, span: VirtualSpan) -> bool {
        let chosen = self.ctx.build_choices.is_some_and(|choices| {
            choices.chosen(span.start) || choices.chosen(span.end.saturating_sub(1))
        });
        let first = self.ctx.elided.partition_point(|&at| at < span.start);
        let touched = self.ctx.elided.get(first).is_some_and(|&at| at <= span.end);
        chosen
            || touched
            || !self.ctx.elided_includes.is_empty()
            || self.ctx.source_context.is_include_fragment()
    }

    /// Keep the parameter modes of a function that writes back an argument, for the calls that
    /// state no mode.
    fn record_write_back_function(&mut self, function: SymbolId, parameters: StmtList) {
        let pools = self.ctx.pools;
        let modes = || {
            pools
                .stmt_iter(parameters)
                .filter_map(|statement| match &statement.kind {
                    StatementKind::DefineParameter { direction, .. } => match direction {
                        ParameterDirection::Input => Some(ParamMode::Input),
                        ParameterDirection::Output => Some(ParamMode::Output),
                        ParameterDirection::InputOutput => Some(ParamMode::InputOutput),
                        ParameterDirection::Return => None,
                    },
                    _ => None,
                })
        };
        if modes().any(|mode| mode != ParamMode::Input) {
            self.symbols
                .record_write_back_modes(function, modes().collect());
        }
    }

    /// Declare one OO method while keeping the scope binding as the stable
    /// anchor for every overload of that name.
    fn declare_method(
        &mut self,
        stmt: &Statement,
        scope: ScopeId,
        name: &Identifier,
        parameters: StmtList,
        data_type: Option<ResolvedType>,
        flags: SymbolFlags,
    ) -> Option<SymbolId> {
        let raw_name = self.ctx.pools.ident(*name);
        let (folded, is_lower) = self.declare_fid(name, raw_name);
        let signature = method_signature(parameters, self.ctx.pools);
        let param_decls: Option<Arc<[MemberParam]>> =
            crate::signature::member_params(parameters, self.ctx.pools).map(Into::into);
        let name_span = VirtualSpan::new(name.span.start, name.span.end);

        let Some(anchor) = self.tree.get(scope).get_in(NamespaceId::Functions, folded) else {
            let folded_str = if is_lower {
                raw_name
            } else {
                self.tree.names().text(folded)
            };
            let sym = self.symbols.insert(Symbol {
                name: atom_from_folded(folded_str),
                namespace: NamespaceId::Functions,
                kind: SymbolKind::Function,
                declared_in: scope,
                declaration: stmt.id,
                name_span,
                data_type,
                read_count: 0,
                write_count: 0,
                flags,
                table_id: None,
            });
            self.tree
                .get_mut(scope)
                .bind(NamespaceId::Functions, folded, sym);
            if !self.arm_path.is_empty() {
                self.decl_arms.insert(sym, self.arm_path.clone());
            }
            self.symbols.record_method_signature(sym, signature);
            if let Some(params) = param_decls {
                self.symbols.record_method_param_decls(sym, params);
            }
            return Some(sym);
        };

        let members: Vec<SymbolId> = self
            .symbols
            .method_overloads(anchor)
            .map_or_else(|| vec![anchor], |members| members.to_vec());
        let matching: Vec<SymbolId> = members
            .iter()
            .copied()
            .filter(|member| self.symbols.method_signature(*member) == Some(signature.as_slice()))
            .collect();
        if !matching.is_empty() {
            if matching.iter().all(|member| self.in_exclusive_arm(*member)) {
                return None;
            }
            let prior_span = self.symbols.get(anchor).name_span;
            self.diagnostics.push(
                Diagnostic::error(
                    diagnostics::SEM0001,
                    format!("`{raw_name}` is already declared in this scope"),
                    resolve_span(self.ctx, name_span),
                )
                .with_label(
                    resolve_span(self.ctx, prior_span),
                    "prior declaration here".into(),
                ),
            );
            return None;
        }

        // Preserve the declaration in the arena, but deliberately do not
        // replace the scope binding: ordinary lookup continues to return the
        // stable anchor and consumers can ask whether it represents a set.
        let symbol_name = if is_lower {
            atom_from_folded(raw_name)
        } else {
            atom_from_folded(self.tree.names().text(folded))
        };
        let sym = self.symbols.insert(Symbol {
            name: symbol_name,
            namespace: NamespaceId::Functions,
            kind: SymbolKind::Function,
            declared_in: scope,
            declaration: stmt.id,
            name_span,
            data_type,
            read_count: 0,
            write_count: 0,
            flags,
            table_id: None,
        });
        self.symbols.record_method_signature(sym, signature);
        if let Some(params) = param_decls {
            self.symbols.record_method_param_decls(sym, params);
        }
        self.symbols.record_method_overload(anchor, sym);
        if !self.arm_path.is_empty() {
            self.decl_arms.insert(sym, self.arm_path.clone());
        }
        Some(sym)
    }

    /// Attach a class or interface header's supertypes to its symbol.
    ///
    /// A no-op when the header named none, so the symbol gets no entry — which is
    /// what makes "declares no parent" distinguishable from "declares one that
    /// resolved to nothing" — and a no-op when [`Self::declare`] refused the
    /// declaration (a duplicate), because there is no symbol of *this* header's
    /// to hang them on and writing them onto the prior declaration's symbol
    /// would attribute one class's parent to another.
    fn record_supertypes(
        &mut self,
        sym: Option<SymbolId>,
        inherits: Option<crate::SupertypeRef>,
        implements: Vec<crate::SupertypeRef>,
    ) {
        let Some(sym) = sym else { return };
        if inherits.is_none() && implements.is_empty() {
            return;
        }
        self.symbols.record_supertypes(
            sym,
            crate::Supertypes {
                inherits,
                implements,
            },
        );
    }

    /// Reconcile FUNCTION prototype(s) with a later (or earlier) definition.
    ///
    /// Returns `Some(prior)` when the collision is a legal prototype/prototype
    /// or prototype/definition pairing; `None` when the caller should emit
    /// SEM0001 (true duplicate definitions).
    fn try_merge_function_prototype(
        &mut self,
        prior: crate::SymbolId,
        stmt: &Statement,
        name_span: VirtualSpan,
        data_type: Option<ResolvedType>,
        incoming_flags: SymbolFlags,
    ) -> Option<crate::SymbolId> {
        let prior_is_proto = self
            .symbols
            .get(prior)
            .flags
            .contains(SymbolFlags::PROTOTYPE);
        let incoming_is_proto = incoming_flags.contains(SymbolFlags::PROTOTYPE);

        match (prior_is_proto, incoming_is_proto) {
            // Prototype then definition — complete the symbol.
            (true, false) => {
                let sym = self.symbols.get_mut(prior);
                sym.declaration = stmt.id;
                sym.name_span = name_span;
                if data_type.is_some() {
                    sym.data_type = data_type;
                }
                sym.flags.remove(SymbolFlags::PROTOTYPE);
                Some(prior)
            }
            // Prototype then prototype — merge (idempotent). Repeated
            // prototypes are idiomatic in ADM2/WebSpeed preprocessed output
            // (e.g. FORWARD + IN SUPER before the full definition).
            (true, true) => Some(prior),
            // Definition then prototype — ignore the redundant prototype.
            (false, true) => Some(prior),
            // Two full definitions — true duplicate.
            (false, false) => None,
        }
    }
}

// ===========================================================================
// Resolve pass
// ===========================================================================

/// Run the resolve pass over `program` given a populated scope tree and
/// symbol table from the declare pass. Walks every expression position,
/// consults the scope chain with namespace narrowing, and populates the
/// `references` side table. Also emits the declared-type entries into the
/// `types` side table and upgrades `DataType::Class(_)` symbol types from
/// `Unknown` to `Class(SymbolId)` where the class is declared in this file.
///
/// Schema-backed resolution: when `ctx.schema` carries tables, buffer
/// symbols' `table_id` links drive field lookup (`Schema::get_by_id` →
/// `Table::get_field`), synthesizing one `Field` symbol per distinct
/// referenced field and one default-`Buffer` symbol per bare table name.
///
/// `declare_revision` is the `SchemaRevision` captured by [`declare_pass`];
/// the tripwire below fires if resolve runs against a schema whose revision
/// differs from the one declare saw, because `TableId`s are dense indices
/// valid only within a single revision — `Schema::get_by_id` is a bare `Vec`
/// index, so a stale id would *silently* read the wrong table.
///
/// Idempotent: per-symbol read/write counts are collected into a local
/// accumulator and written back at end-of-pass, so re-running the pass is a
/// no-op. This is the Salsa-ready invariant called out in plan §C7.
pub fn resolve_pass(
    program: StmtList,
    ctx: &AnalysisContext,
    tree: &ScopeTree,
    symbols: &mut SymbolTable,
    declare_revision: SchemaRevision,
) -> (
    NodeIndexVec<Resolution>,
    NodeIndexVec<ResolvedType>,
    Vec<Diagnostic>,
    ResolveRecords,
) {
    debug_assert_eq!(
        declare_revision,
        ctx.schema.revision(),
        "resolve_pass must run against the same schema revision declare_pass saw"
    );
    symbols.reset_counts();
    symbols.forget_builtin_uses();
    let mut walker = ResolveWalker::new(ctx, tree, symbols, program);
    // Only the block-var-used-outside analysis (LINT0005) reads per-reference
    // scope, and only for hoisted variables. Skip that work wholesale when the
    // declare pass hoisted none — the common case — in O(1).
    walker.track_block_vars = walker.symbols.has_block_scoped_var();
    walker.track_default_records = walker.symbols.has_default_record();
    walker.track_sites = ctx.record_sites || walker.track_default_records;
    // Imports first: the class-type pre-pass immediately below resolves
    // `AS CLASS Foo` through them, so they have to be known before it runs.
    walker.collect_using_imports(program);
    walker.resolve_supertype_edges();
    // A pass over a table that an earlier pass used starts with no open call.
    walker.symbols.take_open_calls();
    walker.upgrade_class_types(program);
    walker.start_bindings(program);
    walker.walk_block(program, ScopeId::ROOT);
    walker.finish_bindings();
    walker.soften_opaque_misses();
    // After the walk, never during it: the only files the index can answer a
    // `SHARED` producer question from are the ones the walk's `RUN` lookups
    // pulled in. See `link_shared_consumers`.
    walker.link_shared_consumers();

    // The counts are in the symbols; a pass over this table again starts them at zero.
    walker.symbols.mark_counted();

    // Flush the outside-defining-block usage facts for block-hoisted variables.
    for (sym, (read_outside, write_outside)) in &walker.block_var_outside {
        let s = walker.symbols.get_mut(*sym);
        if *read_outside {
            s.flags |= crate::SymbolFlags::READ_OUTSIDE_BLOCK;
        }
        if *write_outside {
            s.flags |= crate::SymbolFlags::WRITE_OUTSIDE_BLOCK;
        }
    }

    // Flush the write-back-argument usage fact (LINT0002's OUTPUT-argument
    // exemption).
    for sym in &walker.output_args {
        // A system handle and a built-in type keep no fact of a file.
        if let Some(symbol) = walker.symbols.arena_mut(*sym) {
            symbol.flags |= crate::SymbolFlags::PASSED_AS_OUTPUT_ARG;
        }
    }

    // Flush the unmodelled-statement usage fact (the three count-gated rules'
    // "these counts are not trustworthy" marker).
    for sym in &walker.unmodelled_touch {
        // A built-in type keeps no fact of a file.
        if let Some(symbol) = walker.symbols.arena_mut(*sym) {
            symbol.flags |= crate::SymbolFlags::TOUCHED_BY_UNMODELLED_STATEMENT;
        }
    }

    // Mirror every symbol's declared type into the `types` side table keyed
    // by the declaration's NodeId. Skips builtins and synthesized
    // schema-field/buffer symbols (declaration = DUMMY).
    for (_, sym) in walker.symbols.file_symbols() {
        if sym.declaration == NodeId::DUMMY {
            continue;
        }
        if let Some(ty) = sym.data_type.as_ref() {
            walker.types.insert(sym.declaration, ty.clone());
        }
    }

    (
        walker.references,
        walker.types,
        walker.diagnostics,
        walker.lazy.map(|lazy| lazy.records).unwrap_or_default(),
    )
}

/// Access mode for a resolving reference — drives which counter bumps on
/// [`Symbol`] (`read_count` or `write_count`). `ReadWrite` covers
/// `INPUT-OUTPUT` parameter sites, where the callee both observes and
/// mutates the target.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum AccessMode {
    Read,
    Write,
    ReadWrite,
}

fn direction_access(direction: ParameterDirection) -> AccessMode {
    match direction {
        ParameterDirection::Input => AccessMode::Read,
        ParameterDirection::Output => AccessMode::Write,
        ParameterDirection::InputOutput | ParameterDirection::Return => AccessMode::ReadWrite,
    }
}

struct ResolveWalker<'a> {
    ctx: &'a AnalysisContext<'a>,
    tree: &'a ScopeTree,
    /// The declare-pass symbol table, mutated in place: synthesized
    /// schema-field / default-buffer symbols are inserted mid-walk and
    /// read/write counts flush here at end-of-pass.
    symbols: &'a mut SymbolTable,
    references: NodeIndexVec<Resolution>,
    types: NodeIndexVec<ResolvedType>,
    diagnostics: Vec<Diagnostic>,
    /// Per-symbol `(read_outside, write_outside)` accumulator for block-hoisted
    /// variables: whether the variable is read / written from *outside* the
    /// block it was hoisted out of. Flushed to [`SymbolFlags::READ_OUTSIDE_BLOCK`]
    /// / [`SymbolFlags::WRITE_OUTSIDE_BLOCK`] at end-of-pass (same idempotency
    /// contract as `counts`).
    block_var_outside: FxHashMap<SymbolId, (bool, bool)>,
    /// Symbols passed as a write-back (`OUTPUT` / `INPUT-OUTPUT` / `RETURN`)
    /// argument to a `RUN`. Flushed to [`SymbolFlags::PASSED_AS_OUTPUT_ARG`]
    /// at end-of-pass (same idempotency contract as `counts`). Needs no
    /// tracking gate: it only fires on write-back RUN arguments, which are
    /// rare, and costs one O(1) set insert each.
    output_args: FxHashSet<SymbolId>,
    /// Symbols named by a [`StatementKind::Skipped`] node — a statement form
    /// the parser recognized but did not model. Flushed to
    /// [`SymbolFlags::TOUCHED_BY_UNMODELLED_STATEMENT`] at end-of-pass (same
    /// idempotency contract as `counts`). Deliberately *not* fed into `counts`:
    /// the harvest is lexical, so crediting it as a read or a write would make
    /// the counts lie about what the code does.
    unmodelled_touch: FxHashSet<SymbolId>,
    /// The text being walked has a record in scope whose fields are not read, so
    /// any bare name in it could be a field of that record.
    in_unread_record: bool,
    /// True only when the declare pass hoisted at least one `DEFINE VARIABLE`
    /// out of a block (`SymbolTable::has_block_scoped_var`). The vast majority
    /// of files have none, so callers skip [`Self::note_block_var_use`]
    /// entirely on the resolve hot path.
    track_block_vars: bool,
    /// True only when the declare pass made the default buffer of a `FOR`
    /// (`SymbolTable::has_default_record`), so that a name costs no look at its
    /// symbol in the other files.
    track_default_records: bool,
    /// The `BUFFER t` that [`Self::walk_buffer_phrase`] is in.
    buffer_phrase: Option<ExprId>,
    /// True when a site is recorded or is the use of a default buffer.
    track_sites: bool,
    /// Dedup cache for synthesized schema-field symbols: one symbol per
    /// distinct `(table, field)` referenced, no matter how many times the
    /// field is accessed.
    synth_fields: FxHashMap<(TableId, OxablAtom), SymbolId>,
    /// Dedup cache for synthesized default-buffer symbols: one symbol per
    /// schema table referenced by bare name.
    synth_buffers: FxHashMap<TableId, SymbolId>,
    /// Lazily allocated side caches (synthesized sequences and per-scope bare
    /// field lookup tables). Boxed as one word so files that touch neither pay
    /// no stack space or heap allocation.
    lazy: Option<Box<LazyWalkerState>>,
    /// The class whose body the walk is currently inside, if any. An inherited
    /// member is only reachable from within its subclass, so this is the gate on
    /// consulting [`CrossFileState::inherited`] at all.
    ///
    /// Stays on the walker rather than moving into [`CrossFileState`]: it is one
    /// word, and it is assigned on the ordinary class-walk path rather than from
    /// behind an index gate, so boxing it would buy nothing and cost a branch.
    current_class: Option<SymbolId>,
    /// The type parameters that the header of the class or interface being
    /// walked declares (`T` in `CLASS G<T AS Progress.Lang.Object>`). Such a
    /// name stands for a type that the header of a subclass supplies, so a type
    /// of that spelling is no class to search for.
    type_parameters: Option<TypeArgsId>,
    /// Whether the walk is outside every routine and trigger. Kept with two or
    /// more databases only.
    in_main_block: bool,
    /// The walk is inside a `STATIC` method, constructor or property
    /// accessor, which may reach only static members.
    in_static: bool,
    /// Everything cross-file resolution needs, and **nothing a single-file run
    /// touches** — behind one `Option<Box<…>>` so a run with no index attached
    /// pays one word for the whole apparatus.
    ///
    /// This is a measured shape, not a stylistic one. Inline, the nine
    /// containers inside grew `ResolveWalker` from 296 to 608 bytes, and
    /// constructing and dropping nine empty hash containers per pass cost the
    /// `tiny/resolve` benchmark ~10% of its instruction count — a fixture small
    /// enough that per-run setup *is* the measurement. It is the same lesson
    /// `SymbolTable`'s side maps record: this crate's hot structs are sensitive
    /// to bytes, and machinery a run never uses must not be sitting in them.
    ///
    /// `None` is indistinguishable from empty at every read site (see
    /// [`Self::cross_file`]), so the resolution answers are identical either way.
    cross_file: Option<Box<CrossFileState>>,
    /// The last answer of [`Self::local_supertypes_unread`] with no index: the class, whether its
    /// interfaces were asked about, and the answer. The supertypes of a class of the file are
    /// resolved before the walk, so the answer holds for the whole walk, and the calls of a method
    /// body ask about one class in a row.
    last_unread_supertypes: Option<(SymbolId, bool, bool)>,
    /// Per-pass folded-name lookup cache (for undeclared `NameId`s) and folded
    /// atom cache (for long declared names).
    cache: ResolveNameCache,
}

/// Lazily allocated side caches for [`ResolveWalker`]. Kept behind one
/// `Option<Box<…>>` so files that never reference a sequence or fall back to
/// bare field lookup pay neither stack size nor heap allocation.
#[derive(Default)]
struct LazyWalkerState {
    synth_sequences: FxHashMap<OxablAtom, SymbolId>,
    /// Per-scope cached buffer sources and temp-table field index for bare
    /// field resolution. A scope's entry is built on its first bare-field
    /// lookup. The one later change of a buffer's source, `link_inherited_record`,
    /// runs before any lookup in its block scope.
    bare_fields: FxHashMap<ScopeId, ScopeBareFields>,
    /// Where the statement of the `VAR` list that the walk is inside starts. The
    /// statement of each declarator spans only its own text, and the type sits
    /// between the `VAR` keyword and the first one. A list is rare, so it is
    /// kept here and not in the walker.
    var_list: Option<u32>,
    /// The side tables as the walk makes them.
    records: ResolveRecords,
    /// The bound default buffers. There with two or more databases only.
    driver: Option<Box<Driver>>,
    /// The records that statements put in scope, with one database.
    record_scope: RecordScope,
    /// The records of each `DEFINE QUERY`, for the columns of a browse.
    queries: FxHashMap<OxablAtom, SmallVec<[RecordSource; 4]>>,
    /// The tables with a field of each bare name of a frame that no record the
    /// code used has.
    tables_with: FxHashMap<OxablAtom, SmallVec<[RecordSource; 4]>>,
    /// Whether the source writes `EXCEPT`.
    has_except: Option<bool>,
}

/// Cached entry for a temp-table field name visible in one scope.
#[derive(Debug, Clone, Copy)]
enum TempFieldEntry {
    /// Exactly one temp-table in the scope declares this field name.
    Unique(SymbolId, SymbolId),
    /// Two or more distinct temp-tables in the scope declare this field name.
    Ambiguous,
}

/// Precomputed bare-field lookup data for the records of one level.
#[derive(Default)]
pub(crate) struct ScopeBareFields {
    /// Whether any buffer bound in this scope has no known [`RecordSource`].
    opaque: bool,
    /// Deduplicated schema tables bound by buffers in this scope.
    pub(crate) schema_tables: SmallVec<[TableId; 4]>,
    /// Exact field names declared by temp-tables in this scope (and their
    /// `LIKE` temp-table chains).
    tt_fields: FxHashMap<FoldedNameId, TempFieldEntry>,
    /// Temp-tables in this scope whose `LIKE` chain ends at a schema table.
    tt_like_schema: SmallVec<[(SymbolId, TableId); 2]>,
}

/// Result of looking up a bare field name within a single scope.
enum ScopeBareMatch {
    None,
    Unique(RecordSource, FieldHit),
    Ambiguous,
}

/// The resolve pass's cross-file state: memos, synthesized-symbol caches, and the
/// inherited-member surface. Reached only from behind an `index_loaded` gate.
///
/// Created lazily on the first write, so even a run *with* an index attached that
/// never resolves anything across a file boundary allocates nothing.
#[derive(Default)]
struct CrossFileState {
    /// The buffers and temp-tables each class inherits, for the table a buffer
    /// member reads.
    record_chains: FxHashMap<SymbolId, Arc<InheritedRecords>>,
    /// Classes whose chain reached a workspace ancestor the index could not
    /// supply — one no file declares, or one it declined or failed to read. A
    /// name such a class does not declare may well be a member that ancestor
    /// passes on, so it is not evidence of a missing class. An ancestor the AVM
    /// or a .NET assembly supplies is not the workspace's to supply, and does not
    /// count.
    incomplete_surfaces: FxHashSet<SymbolId>,
    /// Classes whose `INHERITS` chain reaches an ancestor whose members were not
    /// read: one the index could not supply, or a shipped class, whose members
    /// oxabl does not model. Such an ancestor may declare any name the class uses
    /// unqualified. An `IMPLEMENTS` gap does not count, since a class declares
    /// its interfaces' members itself.
    opaque_surfaces: FxHashSet<SymbolId>,
    /// Classes whose surface has a level whose member list the index says is
    /// not whole: another compile may declare more methods.
    partial_surfaces: FxHashSet<SymbolId>,
    /// Classes of this file whose body an include did not arrive in.
    partial_local_classes: FxHashSet<SymbolId>,
    /// Classes on an inheritance cycle, which does not compile.
    cyclic_classes: FxHashSet<SymbolId>,
    /// Classes with any supertype whose members were not read, an interface
    /// or a shipped class included.
    unread_supertypes: FxHashSet<SymbolId>,
    /// The body scope of each class the member lookup asked about; `None` for
    /// a class synthesized from the index.
    class_scopes: FxHashMap<SymbolId, Option<ScopeId>>,
    /// References recorded `NotInScope` inside a class with an opaque surface.
    /// Softened to `External` after the walk, so the receiver path still sees
    /// `NotInScope` and can try the name as a type first.
    opaque_misses: Vec<NodeId>,
    /// The folded names the file's text puts after a keyword that introduces a
    /// handle-like object (`QUERY q`, `FRAME f`, `BUFFER b`, `NEW BUFFER nb`).
    /// Built from the source on first use. None of them is a class.
    widget_names: Option<FxHashSet<OxablAtom>>,
    /// The workspace levels of the surface of each class whose supertype chain was walked,
    /// nearest first, as the index gave them: no member is copied. Holds the *class*, not the
    /// member: the walk is the expensive half (one index lookup per ancestor), so it is
    /// memoized once per class no matter how many members of it are named, and a chain of
    /// depth five under twenty references costs five lookups rather than a hundred.
    surfaces: Surfaces,
    /// What each ancestor contributes to a class in this file, keyed by
    /// `(subclass, folded member name)`. Made for a name when a reference reads it
    /// ([`ResolveWalker::read_surface_name`]); the symbol inside is minted only when a
    /// reference actually names the member.
    inherited: FxHashMap<(SymbolId, OxablAtom), InheritedMember>,
    /// Names an ancestor declares but does **not** pass on to a subclass, keyed
    /// the same way *plus the namespace the member lives in*. Kept because "an
    /// ancestor declares this privately" and "nothing anywhere declares this" are
    /// different facts, and only the second one is an undefined symbol.
    ///
    /// **The namespace is part of the key for the same reason it gates
    /// [`Self::inherited`].** Softening a reference to "an inaccessible member" is
    /// what suppresses its `undefined-symbol` finding, so a namespace-blind key
    /// suppresses across namespaces: a private ancestor *method* named
    /// `calc-secret` would silence the value-namespace reference in
    /// `v-n = calc-secret.`, which names no method at all and is a genuine
    /// undefined symbol. That is a lost true positive, not a conservative
    /// answer — the accessible path has always been namespace-gated, and this is
    /// the same gate on the other branch.
    inherited_inaccessible: FxHashSet<(SymbolId, NamespaceId, OxablAtom)>,
    /// The file's `USING` imports, in the order it wrote them.
    ///
    /// Collected once, before the walk, and only when an index is attached — a
    /// single-file run pays nothing for it.
    imports: Arc<ImportContext>,
    /// Memo for the *workspace* half of a type-name lookup, keyed by the
    /// **as-written** spelling — the exact bytes the source used, unfolded.
    ///
    /// Case-sensitive on purpose, and for the same reason [`BatchIndex`]'s own
    /// `classes` / `programs` memos are: the search underneath derives a file path
    /// from the name, path lookup is case-sensitive, and so two spellings of one
    /// name are two genuinely different questions. Folding the key merges them,
    /// and the merge is not symmetric — a *miss* memoized under `myapp.cache`
    /// would be served to `MyApp.Cache`, which would have found the file. Keying
    /// on the written spelling costs one memo entry per distinct spelling (a
    /// file that writes a class name two ways is already unusual) and cannot
    /// poison.
    ///
    /// The scope-tree half is deliberately not memoized here: it depends on the
    /// reference's scope, and caching a scope-dependent answer under a scope-free
    /// key is how a shadowed name starts resolving to the wrong symbol.
    ///
    /// This is what keeps twenty `NEW Foo()` sites at one index lookup.
    /// Keyed by the spelling as text, not by an atom: a qualified name is no atom of the static
    /// set, and its atom would cost a search of the global set under its lock at each lookup.
    /// Made at the first lookup with an index, so the state of a file that has none stays small.
    type_lookups: Option<Box<SpellingMemo>>,
    /// One synthesized `Types` symbol per indexed class, so `USING MyApp.Foo`
    /// and `NEW MyApp.Foo()` point at the *same* symbol — which is what makes
    /// `ResolvedType::Class` identity comparison work at all.
    synth_classes: FxHashMap<IndexName, SymbolId>,
    /// Reverse of [`Self::synth_classes`]. Two jobs: it is how a member lookup
    /// re-derives the index key from a class symbol (the symbol's own `name` is
    /// the *folded* spelling, which cannot derive a path on a case-sensitive
    /// filesystem), and it is how [`ResolveWalker::walk_member_surface`] tells an
    /// indexed class
    /// symbol apart from a locally declared one.
    indexed_class_of: FxHashMap<SymbolId, IndexName>,
    /// The file that declares each class in [`Self::indexed_class_of`], kept so a
    /// class-naming site can record its dependency without asking the index again.
    indexed_class_file: FxHashMap<SymbolId, IndexedFileId>,
    /// For a type name whose search stopped on [`TypeLookup::Unusable`], keyed
    /// like [`Self::type_lookups`]: the candidate spelling the index located and
    /// could not use, which may be an import's qualified name rather than the
    /// name as written.
    unusable_candidates: FxHashMap<Box<str>, IndexName>,
    /// The candidate [`ResolveWalker::try_indexed_class`] last answered
    /// `Unusable` for, moved into [`Self::unusable_candidates`] by the search.
    last_unusable: Option<IndexName>,
    /// One synthesized `Procedures` symbol per external program a literal `RUN`
    /// resolved to, so two `RUN post-order.p` sites in one file point at the
    /// *same* symbol rather than minting one each.
    synth_programs: FxHashMap<IndexName, SymbolId>,
    /// What the file keeps about the built-in types it uses. Made at the first built-in
    /// answer that mints a symbol, and never for a file that names no built-in type.
    builtin: Option<Box<BuiltinRun>>,
}

/// The entries of member names that a file with a workspace surface takes room for at its first
/// read of a name: the names that a file of a few member references reads.
const ENTRIES_UP_FRONT: usize = 14;

/// The surface of each class that a walk read, sorted by class: a file walks a few classes, and a
/// sorted list is smaller code than one more kind of hash table.
#[derive(Default)]
struct Surfaces(Vec<(SymbolId, Surface)>);

impl Surfaces {
    fn find(&self, class: SymbolId) -> Result<usize, usize> {
        self.0
            .binary_search_by_key(&class.raw(), |&(sym, _)| sym.raw())
    }

    fn get(&self, class: &SymbolId) -> Option<&Surface> {
        let at = self.find(*class).ok()?;
        Some(&self.0[at].1)
    }

    fn get_mut(&mut self, class: &SymbolId) -> Option<&mut Surface> {
        let at = self.find(*class).ok()?;
        Some(&mut self.0[at].1)
    }

    fn contains_key(&self, class: &SymbolId) -> bool {
        self.find(*class).is_ok()
    }

    fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// Record the surface of `class`, which has none yet.
    fn insert(&mut self, class: SymbolId, surface: Surface) {
        let at = self.find(class);
        assert!(at.is_err(), "a class is walked once");
        if let Err(at) = at {
            self.0.insert(at, (class, surface));
        }
    }
}

/// The workspace levels of the surface of one class, and the role they are read in.
struct Surface {
    role: MemberRole,
    levels: SmallVec<[SurfaceLevel; 2]>,
}

impl Surface {
    fn new(role: MemberRole) -> Self {
        Self {
            role,
            levels: SmallVec::new(),
        }
    }
}

/// One workspace level of a surface: the members a class declares, as the index gave them, the
/// file of the class and the imports of that file.
struct SurfaceLevel {
    members: Arc<ClassMembers>,
    file: IndexedFileId,
    imports: Arc<ImportContext>,
}

/// A bit of the static bits of a set of built-in rows: a row of the set is static (an enum
/// value is).
pub(crate) const STATIC_ROWS: u8 = 1;
/// A bit of the static bits of a set of built-in rows: a row of the set is not static.
pub(crate) const INSTANCE_ROWS: u8 = 2;

/// A reference to a member through a receiver: its name, the node that records its
/// resolution, the namespaces it reads and whether it reads or writes.
#[derive(Clone, Copy)]
struct MemberUse<'n> {
    member: &'n Identifier,
    expr_id: NodeId,
    namespaces: &'n [NamespaceId],
    mode: AccessMode,
}

/// The atom carried by the resolution recorded for a run-time-computed `RUN`
/// target.
///
/// [`Resolution::Unresolved`] carries a name so a diagnostic need not reslice the
/// source, and a computed target *has* no name — the identifier inside
/// `VALUE(...)` names the variable holding the target, not the target, and it
/// already owns its own resolution one node down. So the field is empty rather
/// than misleading: the only reason it exists here is that the variant requires
/// it, and [`UnresolvedReason::Unknowable`] is skip-listed by every rule, so no
/// renderer ever reaches it.
const COMPUTED_TARGET: &str = "";

/// `ResolveWalker` is constructed once per resolve pass, and on a small file that
/// construction *is* the measurement: the `tiny/resolve` benchmark regressed ~10%
/// on instruction count when nine cross-file containers were added inline, taking
/// the struct from 296 to 608 bytes. Moving them behind
/// [`ResolveWalker::cross_file`] brought it back.
///
/// So the size is pinned. A new field that pushes past the bound is not
/// necessarily wrong — but it must be a deliberate decision made against a
/// benchmark, not one discovered by CodSpeed after the fact. Prefer
/// [`CrossFileState`] (or a `SymbolTable` side map) for anything the common
/// single-file run does not touch; raise the bound only with a measurement.
///
/// The bound went from 320 to 328 bytes for the one word of [`ResolveNameCache`]:
/// the cache removes more instructions (one lookup/atom per name instead of per
/// use) than the word costs.
const _: () = assert!(
    std::mem::size_of::<ResolveWalker<'_>>() <= 328,
    "ResolveWalker grew: see the note above this assertion before raising the bound"
);

/// Where to look for a declared class type in the source text, and whether an
/// unresolved miss should be recorded for `undefined-symbol`.
#[derive(Clone, Copy)]
enum TypeSearch {
    /// Search `from..to` in the source text and record a miss.
    Range(u32, u32),
    /// The type name sits at the site span itself and a miss is recorded.
    Exact,
    /// Dependency bookkeeping only; do not record an unresolved type finding.
    Silent,
}

/// The range after `name` within `stmt` where an `AS <type>` or `RETURNS
/// <type>` clause sits.
fn search_after(name: Span, stmt: Span, source_len: usize) -> TypeSearch {
    let to = if stmt != Span::DUMMY && stmt.end > name.end {
        stmt.end
    } else {
        u32::try_from(source_len.min(name.end as usize + 4096)).unwrap_or(u32::MAX)
    };
    TypeSearch::Range(name.end, to)
}

/// Where a type name was found, and therefore what a miss on it means.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TypeLookup {
    /// Declared in *this* file — the scope tree answered, and it always wins.
    Local(SymbolId),
    /// Resolved through the workspace index; the symbol is synthesized.
    Indexed(SymbolId),
    /// Supplied by an explicitly external source such as `FROM ASSEMBLY`.
    External,
    /// A documented built-in type that the answer does not settle: an earlier
    /// candidate spelling could be a workspace class that oxabl did not look up,
    /// or the type is generic. The AVM supplies it, so it is no dependency and
    /// no gap, and a reference to it stays `External`.
    Builtin(BuiltinTypeId),
    /// A documented built-in type, and the answer is sure (no earlier candidate
    /// spelling could be a workspace class that oxabl did not look up) and the
    /// type is not generic: a reference to it resolves to the symbol of the
    /// type. The symbol gives the type back (`SymbolTable::builtin_class`), so
    /// that this value stays as small as the others.
    BuiltinSure(SymbolId),
    /// A type of the catalog of .NET types. An assembly supplies it, so like a
    /// built-in type it is no dependency and no gap, and a reference to it
    /// stays `External`; the id lets a member access through it be looked up.
    Dotnet(DotnetTypeId),
    /// An index is attached and no candidate spelling matched a class.
    NotFound,
    /// A file that would declare the class was located and could not be used.
    /// Stops the candidate search: another spelling is not going to make the
    /// located file parse.
    Unusable,
    /// The index declined to choose between candidates.
    Unknowable,
    /// No index is attached and no built-in matched. The workspace is unknown,
    /// so callers use [`UnresolvedReason::External`].
    NotLooked,
}

/// The spellings of type names that a file looked up, with their answers: the memo of
/// [`ResolveWalker::resolve_type_in_workspace`], keyed by the exact text. The first
/// [`SPELLINGS_IN_PLACE`] spellings and their text are kept in place in the state of the file, so
/// the memo of a file that writes a few type names allocates nothing and makes no atom; a file
/// that writes more keeps the others in a map.
#[derive(Default)]
struct SpellingMemo {
    /// The end of each spelling kept in place in `text`, and its answer.
    kept: SmallVec<[(u16, TypeLookup); SPELLINGS_IN_PLACE]>,
    text: SmallVec<[u8; SPELLING_BYTES_IN_PLACE]>,
    more: FxHashMap<Box<str>, TypeLookup>,
}

/// The spellings that [`SpellingMemo`] keeps in place, and the bytes of their text.
const SPELLINGS_IN_PLACE: usize = 8;
const SPELLING_BYTES_IN_PLACE: usize = 128;

impl SpellingMemo {
    /// The answer kept for `raw`, spelled exactly so.
    fn get(&self, raw: &str) -> Option<TypeLookup> {
        assert!(self.kept.len() <= SPELLINGS_IN_PLACE);
        let mut start = 0usize;
        for &(end, answer) in &self.kept {
            let end = usize::from(end);
            if end - start == raw.len() && self.text.get(start..end) == Some(raw.as_bytes()) {
                return Some(answer);
            }
            start = end;
        }
        if self.more.is_empty() {
            return None;
        }
        self.more.get(raw).copied()
    }

    /// Keep `answer` for `raw`, which [`Self::get`] did not find.
    fn insert(&mut self, raw: &str, answer: TypeLookup) {
        debug_assert!(self.get(raw).is_none(), "a spelling is looked up once");
        let end = self.text.len() + raw.len();
        if self.kept.len() < SPELLINGS_IN_PLACE && end <= SPELLING_BYTES_IN_PLACE {
            self.text.extend_from_slice(raw.as_bytes());
            let end = u16::try_from(end);
            assert!(end.is_ok(), "the text in place is below 64 KB");
            self.kept.push((end.unwrap_or(u16::MAX), answer));
        } else {
            self.more.insert(raw.into(), answer);
        }
    }
}

// `type_lookups` holds one of these for each spelling of a type name that a file writes. The
// answer for a sure built-in type is the symbol alone, so that no variant grows it.
const _: () = assert!(std::mem::size_of::<TypeLookup>() <= 8);

/// What one candidate spelling of a type name is, in the compiler's order
/// (OpenEdge 12.8): a `Progress.*` built-in type first, whatever the workspace
/// holds; then a workspace class; then an `OpenEdge.*` or `Ccs.*` built-in
/// type. The AVM implements the `Progress.*` classes, and the others are ABL
/// source on the PROPATH, where the workspace comes first.
pub(crate) enum CandidateAnswer<T> {
    Builtin(BuiltinTypeId),
    Index(T),
    /// Neither: try the next candidate.
    Next,
}

/// [`CandidateAnswer`] for the candidate `name`. `ask_index` asks the
/// workspace, and is not called for a `Progress.*` type; `Some` is an answer
/// the search stops on.
pub(crate) fn lookup_candidate<T>(
    name: &IndexName,
    ask_index: impl FnOnce() -> Option<T>,
) -> CandidateAnswer<T> {
    lookup_spelling(Spelling::whole(name.as_written()), ask_index)
}

/// [`lookup_candidate`] of a spelling, with no atom made: the catalog is asked with the prefix
/// and the name as they are.
pub(crate) fn lookup_spelling<T>(
    spelling: Spelling<'_>,
    ask_index: impl FnOnce() -> Option<T>,
) -> CandidateAnswer<T> {
    let native = spelling.is_progress();
    if native && let Some(ty) = spelling.builtin_type() {
        return CandidateAnswer::Builtin(ty);
    }
    if let Some(answer) = ask_index() {
        return CandidateAnswer::Index(answer);
    }
    if !native && let Some(ty) = spelling.builtin_type() {
        return CandidateAnswer::Builtin(ty);
    }
    CandidateAnswer::Next
}

/// Whether `name` is in `Progress.*`, whose types the AVM supplies itself, so that the
/// compiler binds the built-in type whatever the workspace holds.
fn is_progress_name(name: &IndexName) -> bool {
    name.as_atom()
        .as_bytes()
        .get(..9)
        .is_some_and(|prefix| prefix.eq_ignore_ascii_case(b"progress."))
}

/// Which of a class's members are in play, and how visible they must be.
///
/// One walk serves both, because the *set* of members is the same question in
/// both roles and the memo that answers it should not be duplicated. Only the
/// seed and the accessibility test differ.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum MemberRole {
    /// The class whose body the walk is inside. Its own members come from the
    /// scope tree (they are declared here), so only its *ancestors* contribute,
    /// and `PROTECTED` is reachable.
    Subclass,
    /// A class reached from outside — through a variable's declared type, a
    /// `NEW`, or a type name used as a receiver. Its own members are in play,
    /// and only `PUBLIC` ones are reachable.
    Outside,
}

/// How a receiver reaches its class, which decides the members it reaches.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ReceiverRole {
    /// A value of the class: a variable, `NEW`, `CAST`, a member or a call.
    Instance,
    /// The class's type name: a static `Cls:Member`.
    TypeName,
    /// `THIS-OBJECT` in the class body.
    ThisObject,
    /// `SUPER` in the class body: only what the class inherits.
    Super,
}

/// One class-typed declaration found by the pre-pass, and what to do about it.
enum ClassTypedDecl<'p> {
    /// The named class is declared in this file: upgrade the declaration's
    /// `data_type` to `Class(sym)`, exactly as before cross-file resolution
    /// existed.
    Local(SymbolId, ResolvedType),
    /// The named class is not declared in this file, and an index is attached
    /// that might know it. Carries the declared symbol, the class name as
    /// written (borrowed from the program: no atom is made for it), and a span
    /// to hang a synthesized symbol on.
    Foreign(SymbolId, &'p str, VirtualSpan),
    /// The variable of a `CATCH` block, in the scope given, and the class it
    /// names as written. Only a documented built-in class is recorded, for
    /// completion: the variable keeps its `Unknown` type, so no check reads
    /// a new fact.
    Catch(SymbolId, ScopeId, &'p str),
}

/// One step of [`ResolveWalker::lookup_inherited`].
enum LookupStep {
    /// The entry of the name is there, with no symbol yet: mint it.
    Mint(SymbolKind, NamespaceId, Option<MemberRecord>),
    /// Add the built-in rows of the name, then look again: always when the flag is set, else
    /// when the name may be one of `Progress.Lang.Object`.
    ProbeIf(bool),
    /// The name has no entry yet: read it from the workspace levels of the surface, then look
    /// again.
    Read,
}

/// The kind and the namespace of the member that a row of the catalog with the flags `flags`
/// is, or `None` for a constructor, which is a candidate of `NEW` only.
#[inline]
pub(crate) fn row_shape(flags: u32) -> Option<(SymbolKind, NamespaceId)> {
    match BuiltinMemberKind::from_bits(flags & member_flags::KIND_MASK)? {
        BuiltinMemberKind::Method => Some((SymbolKind::Function, NamespaceId::Functions)),
        BuiltinMemberKind::Property
        | BuiltinMemberKind::Variable
        | BuiltinMemberKind::EnumValue => Some((SymbolKind::Property, NamespaceId::Values)),
        BuiltinMemberKind::Event => Some((SymbolKind::Event, NamespaceId::Events)),
        BuiltinMemberKind::Constructor => None,
    }
}

/// The access and the static flag that a symbol of a row with the flags `flags` has: an enum
/// value is static.
#[inline]
pub(crate) fn row_symbol_flags(flags: u32) -> SymbolFlags {
    let access = if flags & member_flags::PROTECTED != 0 {
        SymbolFlags::PROTECTED
    } else {
        SymbolFlags::PUBLIC
    };
    let enum_value = BuiltinMemberKind::from_bits(flags & member_flags::KIND_MASK)
        == Some(BuiltinMemberKind::EnumValue);
    access
        | flag_if(
            flags & member_flags::STATIC != 0 || enum_value,
            SymbolFlags::STATIC,
        )
}

/// What the enclosing class's inherited surface says about a name.
enum InheritedLookup {
    /// A member the class inherits, with the symbol synthesized for it.
    Member(SymbolId),
    /// A name an ancestor declares and does not pass on — `PRIVATE`, or
    /// package-private, which the index treats conservatively because it does not
    /// model packages. Not a resolution, but a fact about the workspace rather
    /// than a missing declaration.
    Inaccessible,
    /// Nothing in the chain contributes the name.
    Absent,
}

/// One member an ancestor contributes to a class in this file: enough to mint a
/// symbol for it without asking the index again, plus that symbol once minted.
///
/// Split from the synthesis itself so an inherited member nobody names never
/// reaches the symbol table at all — the alternative, materializing a whole
/// ancestor's surface on first contact, would grow every subclass's symbol table
/// by its parent's full member list and give each entry a `name_span` pointing at
/// whichever unrelated reference happened to trigger the walk.
struct InheritedMember {
    kind: SymbolKind,
    /// Namespace the member resolves in — `Functions` for a method,
    /// `Values` for a property, matching where the declare pass binds a locally
    /// declared one. Checked against the reference site's candidate namespaces so
    /// a call never resolves to an inherited property, nor a bare read to an
    /// inherited method.
    namespace: NamespaceId,
    /// One entry for a property or a data member: the nearest declaration. For
    /// a method, every declaration of the name on the surface, nearest first,
    /// one for each parameter list (an `OVERRIDE` and the method it overrides
    /// count once).
    candidates: Candidates,
    /// The table a buffer member is `FOR`, resolved when the symbol is minted.
    record: Option<MemberRecord>,
    /// `None` until the first reference names this member. For a method, the
    /// symbol of the first candidate, which anchors the overload set.
    symbol: Option<SymbolId>,
    /// Two declarations of the name that oxabl cannot tell from one overload of the other
    /// (a class name that it does not resolve in both): the set may have fewer methods than
    /// it holds, so a call is not typed from it.
    open: bool,
    /// The built-in rows of the name were added (`probe_builtin`).
    probed: bool,
}

/// The declarations of an inherited member, nearest first: most names have one.
type Candidates = SmallVec<[InheritedCandidate; 1]>;

/// The supertype names a walk of a surface has still to read, each with whether it is on the
/// `INHERITS` chain, in the order they were found; a slot that was read is `None`.
type SupertypeQueue = SmallVec<[Option<(IndexName, bool)>; 4]>;

/// One declaration of an inherited member: a row, read in place where it is, with no copy of
/// it. The flags are in each variant.
#[derive(Clone, Copy)]
enum InheritedCandidate {
    /// A row of a workspace level of the surface of the class: the member `row` of the level
    /// `level` of [`Surface::levels`], as the index describes it.
    Workspace {
        level: u16,
        row: u32,
        flags: SymbolFlags,
    },
    /// A row of the built-in catalog.
    Builtin {
        row: BuiltinMemberId,
        flags: SymbolFlags,
    },
}

// The entry of a name holds its first declaration in place: keep a declaration three words.
const _: () = assert!(std::mem::size_of::<InheritedCandidate>() <= 12);

/// The member `row` of the level `level` of `levels`, and the level.
fn level_row(levels: &[SurfaceLevel], level: u16, row: u32) -> (&MemberDescriptor, &SurfaceLevel) {
    let at = &levels[usize::from(level)];
    (&at.members[row as usize], at)
}

/// Whether two declarations of one method name have one parameter list.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Sameness {
    /// The same list: the farther declaration is the method the nearer one overrides.
    Same,
    /// Two lists that differ for sure: an overload.
    Different,
    /// oxabl cannot tell (a class name that it does not resolve in both).
    Unclear,
}

impl InheritedCandidate {
    /// Whether `self` and `other` have the same parameter list, as far as oxabl can tell. A
    /// workspace list is compared as the declaring file wrote it, a built-in list as the
    /// catalog gives it, with the types of the catalog written as qualified names. A workspace
    /// row is one of `levels`, the levels of the surface of the class.
    fn sameness(&self, other: &InheritedCandidate, levels: &[SurfaceLevel]) -> Sameness {
        use InheritedCandidate::{Builtin, Workspace};
        let params = |level, row| &level_row(levels, level, row).0.params;
        match (*self, *other) {
            (
                Workspace { level, row, .. },
                Workspace {
                    level: l, row: r, ..
                },
            ) => {
                let (a, b) = (params(level, row), params(l, r));
                if a.is_some() && a == b {
                    Sameness::Same
                } else {
                    Sameness::Different
                }
            }
            (Builtin { row: a, .. }, Builtin { row: b, .. }) => {
                let catalog = Catalog::shipped();
                let (a, b) = (catalog.member(a), catalog.member(b));
                let mut a = a.params();
                let mut b = b.params();
                if a.len() != b.len() {
                    return Sameness::Different;
                }
                if a.all(|x| b.next().is_some_and(|y| x.mode == y.mode && x.ty == y.ty)) {
                    Sameness::Same
                } else {
                    Sameness::Different
                }
            }
            (Workspace { level, row, .. }, Builtin { row: id, .. })
            | (Builtin { row: id, .. }, Workspace { level, row, .. }) => match params(level, row) {
                Some(decls) => workspace_vs_builtin(decls, Catalog::shipped().member(id)),
                None => Sameness::Unclear,
            },
        }
    }
}

/// [`InheritedCandidate::sameness`] of a workspace parameter list and a built-in row.
pub(crate) fn workspace_vs_builtin(decls: &[MemberParam], row: MemberView<'_>) -> Sameness {
    let params = row.params();
    if decls.len() != params.len() {
        return Sameness::Different;
    }
    let mut verdict = Sameness::Same;
    for (decl, param) in decls.iter().zip(params) {
        match param_sameness(decl, param) {
            Sameness::Different => return Sameness::Different,
            Sameness::Unclear => verdict = Sameness::Unclear,
            Sameness::Same => {}
        }
    }
    verdict
}

/// Whether the workspace parameter `decl` and the built-in parameter `param` are one type.
fn param_sameness(decl: &MemberParam, param: BuiltinParam) -> Sameness {
    if decl.mode != param.mode {
        return Sameness::Different;
    }
    let same = |yes: bool| {
        if yes {
            Sameness::Same
        } else {
            Sameness::Different
        }
    };
    match (&decl.shape, param.ty) {
        (MemberParamShape::Buffer, BuiltinType::Shape(BuiltinShape::Buffer))
        | (MemberParamShape::Table, BuiltinType::Shape(BuiltinShape::Table))
        | (MemberParamShape::TableHandle, BuiltinType::Shape(BuiltinShape::TableHandle))
        | (MemberParamShape::Dataset, BuiltinType::Shape(BuiltinShape::Dataset))
        | (MemberParamShape::DatasetHandle, BuiltinType::Shape(BuiltinShape::DatasetHandle)) => {
            Sameness::Same
        }
        (MemberParamShape::Value(MemberType::Portable(ty)), BuiltinType::Primitive(p, e)) => {
            same(*ty.as_resolved() == builtin_primitive(p, e))
        }
        // A primitive, or an array of one, is never a class.
        (MemberParamShape::Value(MemberType::Portable(ty)), BuiltinType::Class(..)) => {
            if matches!(ty.as_resolved(), ResolvedType::Unknown) {
                Sameness::Unclear
            } else {
                Sameness::Different
            }
        }
        (MemberParamShape::Value(MemberType::Named(name)), BuiltinType::Class(id, e)) => {
            // A name with a package is the type or it is another type. A bare name depends on
            // the imports of the declaring file.
            let written = name.as_written();
            if e != Extent::Scalar || !written.contains('.') {
                Sameness::Unclear
            } else {
                same(written.eq_ignore_ascii_case(Catalog::shipped().ty(id).name()))
            }
        }
        (MemberParamShape::Value(MemberType::Named(_)), BuiltinType::Primitive(..)) => {
            Sameness::Different
        }
        (
            MemberParamShape::Value(_),
            BuiltinType::Shape(_)
            | BuiltinType::GenericInstance(..)
            | BuiltinType::TypeParam(..)
            | BuiltinType::External(..)
            | BuiltinType::Any
            | BuiltinType::SelfType
            | BuiltinType::Unknown
            | BuiltinType::Void,
        ) => Sameness::Unclear,
        _ => Sameness::Different,
    }
}

impl<'a> ResolveWalker<'a> {
    fn new(
        ctx: &'a AnalysisContext<'a>,
        tree: &'a ScopeTree,
        symbols: &'a mut SymbolTable,
        program: StmtList,
    ) -> Self {
        ResolveWalker {
            ctx,
            tree,
            symbols,
            // Sized once: check_pass types nearly every expression, and a
            // table grown as higher ids appear reallocates on the way.
            references: NodeIndexVec::for_program(program, ctx.pools),
            types: NodeIndexVec::for_program(program, ctx.pools),
            diagnostics: Vec::new(),
            block_var_outside: FxHashMap::default(),
            output_args: FxHashSet::default(),
            unmodelled_touch: FxHashSet::default(),
            in_unread_record: false,
            track_block_vars: false,
            track_default_records: false,
            buffer_phrase: None,
            track_sites: false,
            synth_fields: FxHashMap::default(),
            synth_buffers: FxHashMap::default(),
            lazy: None,
            current_class: None,
            type_parameters: None,
            in_main_block: true,
            in_static: false,
            // Deliberately not created here, not even when an index *is*
            // attached: the first cross-file write creates it, so the cost is
            // paid by the run that has something to put in it.
            cross_file: None,
            last_unread_supertypes: None,
            cache: ResolveNameCache::default(),
        }
    }

    /// The folded id of an identifier of the program, or `None` when no
    /// declared name or system handle folds to it (so it is bound nowhere).
    #[inline]
    fn fid(&self, id: &Identifier) -> Option<FoldedNameId> {
        if let Some(fid) = self.tree.names().try_id_of(id.name) {
            return Some(fid);
        }
        self.cache
            .lookup_pool_name(self.tree.names(), &self.ctx.pools.names, id.name)
    }

    /// The folded atom of `id`, reusing its pre-folded id when already known.
    #[inline]
    fn atom_of_ident(&self, id: &Identifier, folded: Option<FoldedNameId>) -> OxablAtom {
        self.cache
            .atom_of(self.tree.names(), &self.ctx.pools.names, id.name, folded)
    }

    /// The folded atom of `id`, for what the pass records or asks the schema,
    /// whose names are atoms.
    #[inline]
    fn atom_of(&self, id: &Identifier) -> OxablAtom {
        let folded = self.tree.names().try_id_of(id.name);
        self.cache
            .atom_of(self.tree.names(), &self.ctx.pools.names, id.name, folded)
    }

    /// The id of a name that did not come from an identifier, or `None` when
    /// no declared name folds to it, so it is bound nowhere in the file.
    #[inline]
    fn fid_of_text(&self, text: &str) -> Option<FoldedNameId> {
        self.tree.names().lookup(text)
    }

    /// Read side of the cross-file state.
    ///
    /// `None` means "nothing has been recorded", which every caller must treat
    /// exactly as it treats an empty map — that equivalence is what makes the
    /// boxing invisible to resolution. A caller reaching this without an index
    /// attached therefore still gets today's answer rather than a wrong one.
    fn cross_file(&self) -> Option<&CrossFileState> {
        self.cross_file.as_deref()
    }

    /// Write side of the cross-file state, created on first use.
    ///
    /// Imports also use this state when only built-in types are available.
    /// Returning `&mut` rather than an `Option` keeps the call sites readable; the price
    /// is that it borrows all of `self`, so a site that also needs
    /// `self.symbols` must scope the borrow (see [`Self::lookup_inherited`]).
    fn cross_file_mut(&mut self) -> &mut CrossFileState {
        self.cross_file.get_or_insert_with(Default::default)
    }

    /// The file's `USING` imports.
    ///
    /// Shared rather than borrowed because the searches that read it need
    /// `&mut self` to mint symbols while they iterate.
    fn imports(&self) -> Arc<ImportContext> {
        self.cross_file()
            .map_or_else(Arc::default, |cf| Arc::clone(&cf.imports))
    }

    /// Record the file's `USING` imports before anything tries to resolve a
    /// type name through them.
    fn collect_using_imports(&mut self, program: StmtList) {
        let imports = ImportContext::from_statements(program, self.ctx.pools);
        if !imports.is_empty() {
            let imports = Arc::new(imports);
            // The table keeps them for the surface walk, which needs an index,
            // and for editor features that read a catalog of .NET types. A run
            // with neither has no reader: keeping the last reference
            // would also move the free of the context into the table's drop.
            if self.ctx.index_loaded || self.ctx.dotnet.is_some() {
                self.symbols.record_imports(Arc::clone(&imports));
            }
            self.cross_file_mut().imports = imports;
        }
    }

    /// Resolve authored class/interface header names once, preserving their
    /// spelling for diagnostics while giving the type lattice stable identity
    /// edges. In particular, `INHERITS base` under `USING pkg.base` must point
    /// at the synthesized `pkg.base` symbol rather than be looked up later by
    /// the short spelling.
    fn resolve_supertype_edges(&mut self) {
        let classes: Vec<(SymbolId, ScopeId, Vec<SupertypeRef>)> = self
            .symbols
            .file_symbols()
            .filter(|(_, symbol)| {
                matches!(symbol.kind, SymbolKind::Class | SymbolKind::Interface)
                    && symbol.declaration != NodeId::DUMMY
            })
            .filter_map(|(id, symbol)| {
                let supers = self.symbols.supertypes(id)?;
                Some((
                    id,
                    symbol.declared_in,
                    supers
                        .inherits
                        .iter()
                        .chain(&supers.implements)
                        .cloned()
                        .collect(),
                ))
            })
            .collect();

        for (class, scope, authored) in classes {
            let mut resolved = Vec::new();
            for parent in authored {
                let authored_name = parent.name.as_written();
                let lookup = self.resolve_type_name(authored_name, scope, parent.name_span);
                self.note_class_site(authored_name, lookup, parent.name_span);
                match lookup {
                    TypeLookup::Local(parent)
                    | TypeLookup::Indexed(parent)
                    | TypeLookup::BuiltinSure(parent) => {
                        if !resolved.contains(&parent) {
                            resolved.push(parent);
                        }
                    }
                    // A .NET class never inherits a workspace class. A built-in type that
                    // may not be the one meant leaves the chain open.
                    TypeLookup::Builtin(_) => self.symbols.record_incomplete_chain(class),
                    TypeLookup::Dotnet(_) | TypeLookup::External => {}
                    TypeLookup::NotFound => {
                        self.symbols.record_incomplete_chain(class);
                        self.record_unresolved_declared_type(
                            authored_name,
                            parent.name_span,
                            TypeSearch::Exact,
                        );
                    }
                    TypeLookup::Unusable | TypeLookup::Unknowable => {
                        self.symbols.record_incomplete_chain(class)
                    }
                    // No index: nothing was searched, and a single-file
                    // analysis keeps its answer.
                    TypeLookup::NotLooked => {}
                }
            }
            self.symbols.record_resolved_supertypes(class, resolved);
        }
    }

    /// Resolve a type name written at `scope`, in the one order every caller
    /// shares. Stated here because the reference entries it produces are what
    /// downstream units and the analyze envelope read out:
    ///
    /// 1. **The local scope tree's `Types` namespace**, from `scope` outward.
    ///    Always first, always winning: a class declared in this file must
    ///    shadow a workspace class of the same name, and the scope tree is the
    ///    only thing that knows about the former.
    /// 2. The name **as a fully-qualified index key**, when it contains a dot.
    ///    A dotted name is most often already qualified, so that is tried
    ///    before any import is applied to it.
    /// 3. Each **explicit `USING <package>.<Name>`** whose simple name matches,
    ///    in the order the file wrote its `USING` statements.
    /// 4. Each **wildcard `USING <package>.*` prefix**, in the order the file
    ///    wrote them, as `prefix + name`.
    /// 5. The name as a fully-qualified index key when it contains **no** dot —
    ///    a class in the unnamed package, tried late because an undotted name is
    ///    far more often an import than a root-level class.
    /// 6. The `Progress.Lang` class the AVM's implicit `USING Progress.Lang.*`
    ///    supplies for a bare name, below every import the file writes. No
    ///    workspace file is meant to hold it, but one that does still links,
    ///    because a lost edge is the worse mistake.
    /// 7. The miss. A bare name of a `Progress.Lang` class is not one for the
    ///    purposes of a gap, since the AVM supplies it.
    ///    [`Self::tried_a_shipped_namespace`] says so.
    ///
    /// First match wins at every step. An [`IndexAnswer::Unknowable`] at any
    /// step short-circuits rather than falling through to the next candidate:
    /// the index only says that when it found an ambiguity worth declining over,
    /// and trying a different spelling would silently paper over it.
    fn resolve_type_name(
        &mut self,
        raw: &str,
        scope: ScopeId,
        use_span: VirtualSpan,
    ) -> TypeLookup {
        if let Some(sym) = self.tree.resolve_name(scope, NamespaceId::Types, raw) {
            return TypeLookup::Local(sym);
        }
        if self.names_a_type_parameter(raw) {
            return TypeLookup::External;
        }
        self.resolve_type_in_workspace(raw, use_span)
    }

    /// The classes that a header names between angle brackets: the constraints
    /// of its type parameters and the arguments of its supertypes. Each is read
    /// as a class of the file's imports, so a class that no file declares is a
    /// gap in the edges like any other. A type parameter of the header itself
    /// names no class.
    fn note_header_types(
        &mut self,
        type_parameters: Option<TypeArgsId>,
        supertype_arguments: Option<TypeArgsId>,
        scope: ScopeId,
    ) {
        if !self.ctx.index_loaded {
            return;
        }
        let pools = self.ctx.pools;
        if let Some(id) = type_parameters {
            for parameter in &pools.type_args(id).0 {
                self.note_type_arguments(&parameter.arguments, scope, TypeSearch::Exact);
            }
        }
        if let Some(id) = supertype_arguments {
            self.note_type_arguments(pools.type_args(id), scope, TypeSearch::Exact);
        }
    }

    /// Whether `raw` is a type parameter of the class or interface being
    /// walked. Its type is not known here, and no file declares it.
    fn names_a_type_parameter(&self, raw: &str) -> bool {
        let pools = self.ctx.pools;
        self.type_parameters.is_some_and(|id| {
            pools
                .type_args(id)
                .0
                .iter()
                .any(|parameter| pools.ident(parameter.name).eq_ignore_ascii_case(raw))
        })
    }

    /// Steps 2-7 of [`Self::resolve_type_name`], memoized by the folded name.
    ///
    /// Split out because two callers have already done step 1 themselves — the
    /// receiver path resolves the identifier normally before softening it, and
    /// the class-typed-declaration pre-pass looks the class up in the scope tree
    /// to decide whether it is foreign at all.
    fn resolve_type_in_workspace(&mut self, raw: &str, use_span: VirtualSpan) -> TypeLookup {
        if !self.ctx.index_loaded {
            return self.search_without_index(raw, use_span);
        }
        // The as-written spelling, *not* `fold_atom(raw)`. Every candidate this
        // memo caches an answer for is derived from `raw` verbatim and looked up
        // on a case-sensitive path, so folding the key would serve one spelling's
        // answer to another that would have resolved differently. Matches
        // `BatchIndex`'s `classes` memo one layer down, which keys on
        // `IndexName::as_written_atom` for exactly this reason — a memo above a
        // case-sensitive memo has to be at least as case-sensitive, or it
        // reintroduces the poisoning the lower one avoided.
        // `copied()` ends the borrow on the memo before the miss path takes
        // `&mut self` below.
        if let Some(hit) = self
            .cross_file()
            .and_then(|cf| cf.type_lookups.as_deref()?.get(raw))
        {
            return hit;
        }
        let answer = self.search_type_in_workspace(raw, use_span);
        let cf = self.cross_file_mut();
        if answer == TypeLookup::Unusable
            && let Some(candidate) = cf.last_unusable.take()
        {
            cf.unusable_candidates.insert(raw.into(), candidate);
        }
        cf.type_lookups
            .get_or_insert_with(Box::default)
            .insert(raw, answer);
        answer
    }

    /// [`Self::resolve_type_in_workspace`] with no index. Only a sure built-in answer is kept (in
    /// the `BuiltinRun`, by spelling): it is the one that mints a symbol, and a file asks for it
    /// again (`DEFINE VARIABLE e AS AppError` and then `NEW AppError()`). Any other answer is a
    /// catalog search that missed, and a file that has no built-in type must make no state for it.
    fn search_without_index(&mut self, raw: &str, use_span: VirtualSpan) -> TypeLookup {
        if let Some(sym) = self
            .cross_file()
            .and_then(|cf| cf.builtin.as_deref())
            .and_then(|run| run.spelled(raw))
        {
            return TypeLookup::BuiltinSure(sym);
        }
        match self.search_type_in_workspace(raw, use_span) {
            TypeLookup::NotFound => TypeLookup::NotLooked,
            answer @ TypeLookup::BuiltinSure(sym) => {
                if let Some(run) = self.cross_file_mut().builtin.as_deref_mut() {
                    run.keep_spelling(raw, sym);
                }
                answer
            }
            answer => answer,
        }
    }

    /// The uncached search. Never call directly — [`Self::resolve_type_in_workspace`]
    /// is the memoized door, and an index lookup per reference is exactly the
    /// cost this unit is benchmarked against.
    #[inline]
    fn search_type_in_workspace(&mut self, raw: &str, use_span: VirtualSpan) -> TypeLookup {
        let imports = self.imports();
        self.search_in_imports((raw, None), &imports, false, use_span)
    }

    /// Steps 2-6 of [`Self::resolve_type_name`] for a name written in a file
    /// whose imports are `imports`: the analysed file's own, or those of the
    /// file that declares an indexed class, which is where that class's header
    /// names mean what they say.
    ///
    /// `local` also looks each candidate up in this file's `Types` namespace,
    /// for a header written elsewhere whose parent may be a class declared
    /// here; a name written in this file has had step 1 already.
    ///
    /// Each candidate spelling is read in the compiler's order (OpenEdge 12.8):
    /// a `Progress.*` built-in type first, whatever the workspace holds; then
    /// the workspace; then an `OpenEdge.*` or `Ccs.*` built-in type. The answer
    /// for a built-in type is sure only when every earlier candidate was
    /// looked up (see [`TypeLookup::Builtin`]).
    ///
    /// `known` is the name `raw` as an [`IndexName`] when the caller has one (a supertype or a
    /// member type that the index gave): the candidate that is `raw` itself is asked with it, so
    /// no atom is made for it.
    fn search_in_imports(
        &mut self,
        (raw, known): (&str, Option<&IndexName>),
        imports: &ImportContext,
        local: bool,
        use_span: VirtualSpan,
    ) -> TypeLookup {
        let searched = self.ctx.index_loaded && self.ctx.index_searches_paths;
        let dotted = raw.contains('.');
        let unseen = !dotted && imports.has_unseen_imports();
        let mut unlooked = false;
        // A spelling is asked of the scope tree and the catalog as it is; only a question to the
        // index makes its atoms.
        for candidate in imports.spellings_of(raw, dotted) {
            // An import from an assembly: no workspace file supplies it, and the catalog of
            // .NET types may.
            if candidate.is_assembly() {
                return self
                    .dotnet_lookup(candidate)
                    .unwrap_or(TypeLookup::External);
            }
            if local
                && let Some(sym) = candidate.with_text(|text| {
                    self.tree
                        .resolve_name(ScopeId::ROOT, NamespaceId::Types, text)
                })
            {
                return TypeLookup::Local(sym);
            }
            let asked = lookup_spelling(candidate, || {
                self.ctx
                    .index_loaded
                    .then(|| self.try_indexed_class(&candidate.index_name_or(known), use_span))
                    .flatten()
            });
            match asked {
                CandidateAnswer::Builtin(ty) => {
                    return self.builtin_lookup(ty, !unlooked && !unseen);
                }
                CandidateAnswer::Index(answer) => return answer,
                CandidateAnswer::Next => unlooked |= !searched,
            }
            if let Some(answer) = self.dotnet_lookup(candidate) {
                return answer;
            }
        }
        TypeLookup::NotFound
    }

    /// The answer for the built-in type `ty`, which a candidate spelling spells, with its
    /// symbol when the answer is `sure` and the type is not generic.
    fn builtin_lookup(&mut self, ty: BuiltinTypeId, sure: bool) -> TypeLookup {
        if sure && !Catalog::shipped().ty(ty).is_generic() {
            TypeLookup::BuiltinSure(self.builtin_type_symbol(ty))
        } else {
            TypeLookup::Builtin(ty)
        }
    }

    /// The symbol of the built-in type `ty`, which the file names: the same for every file
    /// ([`SymbolId::builtin`]), so nothing is made for it. The first one makes the built-in
    /// state of the file, and each is a built-in use of the file.
    fn builtin_type_symbol(&mut self, ty: BuiltinTypeId) -> SymbolId {
        self.cross_file_mut()
            .builtin
            .get_or_insert_with(BuiltinRun::new);
        self.symbols.record_builtin_type_use(ty);
        SymbolId::builtin(ty)
    }

    /// The type of the catalog of .NET types that `name` spells, when a catalog
    /// is attached and holds it. Asked after the workspace and the built-in
    /// classes, so neither is ever shadowed by a .NET type.
    fn dotnet_lookup(&self, name: Spelling<'_>) -> Option<TypeLookup> {
        let catalog = self.ctx.dotnet?;
        name.with_text(|text| catalog.find_type_id(text))
            .map(TypeLookup::Dotnet)
    }

    /// The reason a literal `RUN` target that no configured path supplies gets.
    ///
    /// A target with no file extension is held back from
    /// [`UnresolvedReason::AbsentFromWorkspace`], because a path search is not the
    /// mechanism the AVM would have used and a miss therefore proves nothing.
    /// `RUN post-order` means an internal procedure first: this file's own, then
    /// any registered `SUPER PROCEDURE`'s. oxabl models neither super-procedure
    /// registration nor persistent handles, so a miss here is inconclusive rather
    /// than a fact about the workspace, and the honest answer is
    /// [`UnresolvedReason::External`]. `RUN post-order.p` names a file and is
    /// judged normally. A target that starts with `..` is relative to a directory
    /// the search paths do not cover, so it is inconclusive too.
    ///
    /// Measured, not guessed: without it the great majority of a real codebase's
    /// new findings were extension-less internal calls, every one of them correct
    /// ABL.
    fn run_miss_reason(&self, raw: &str, name: &OxablAtom) -> UnresolvedReason {
        if !run_miss_is_reported(raw) {
            return UnresolvedReason::External;
        }
        self.absent_reason(name)
    }

    /// Whether any spelling the workspace search *would have tried* for the type
    /// name `raw` lives in a namespace the AVM ships.
    ///
    /// The reference's own spelling is rarely the qualified one: `NEW JsonObject()`
    /// under `USING Progress.Json.ObjectModel.JsonObject.` is searched for as the
    /// qualified name and recorded under the bare one, so checking the bare name
    /// alone would let every shipped class through as absent. Both import forms
    /// count — an explicit import that maps this simple name, and any wildcard
    /// prefix in scope when `raw` is bare, since under a shipped wildcard *that
    /// bare name* could be a shipped class and the miss is inconclusive. A
    /// qualified spelling cannot be supplied by a wildcard and must stand on
    /// its own namespace; otherwise one `USING Progress.Lang.*` would exempt
    /// every unrelated qualified typo in the file. The implicit `Progress.Lang`
    /// import is not a wildcard in that sense: it exempts only the names of the
    /// classes that namespace ships, so a bare name it does not supply is still
    /// a real miss.
    fn tried_a_shipped_namespace(&self, raw: &str) -> bool {
        let imports = self.imports();
        names_shipped_class(&imports, raw) || self.tried_a_dotnet_namespace(&imports, raw)
    }

    /// Whether a spelling the search tried for the type name `raw` lives in a
    /// namespace of the catalog of .NET types. A name of such a namespace that
    /// the catalog lacks is still a .NET type, from an assembly that the catalog
    /// was not built from or has outgrown, so its absence says nothing about the
    /// workspace. Same candidates as [`names_shipped_class`]: the name itself, an
    /// explicit import of its simple name, and each wildcard prefix for a bare
    /// name.
    fn tried_a_dotnet_namespace(&self, imports: &ImportContext, raw: &str) -> bool {
        let Some(catalog) = self.ctx.dotnet else {
            return false;
        };
        let in_catalog = |qualified: &str| {
            qualified
                .rsplit_once('.')
                .is_some_and(|(namespace, _)| catalog.has_namespace(namespace))
        };
        if raw.contains('.') {
            return in_catalog(raw);
        }
        imports.explicit_all(raw).any(in_catalog)
            || imports
                .prefixes()
                .any(|prefix| catalog.has_namespace(prefix.trim_end_matches('.')))
    }

    /// Whether any spelling the workspace search would have tried for `raw`
    /// lies under a prefix configured in `[build.external_packages]`.
    fn tried_an_external_package(&self, raw: &str) -> bool {
        names_external_package(&self.imports(), self.ctx.external_packages, raw)
    }

    /// Whether the compile has already loaded the class that `raw` names, by
    /// another spelling. The AVM answers a later spelling from the type it
    /// holds, whatever its case, so only a spelling before the right one, or
    /// with none, fails to resolve.
    fn class_loaded_earlier(&self, raw: &str) -> bool {
        matches!(
            self.symbols.class_lookup(&self.class_miss_key(raw)),
            Some(ClassLookup::Linked(_))
        )
    }

    /// [`Self::absent_reason`] for a *type* name at `span`, failing closed when
    /// the workspace or file may supply the class outside the source listing.
    fn absent_type_reason_at(&self, raw: &str, name: &OxablAtom, span: Span) -> UnresolvedReason {
        let unseen_include = !raw.contains('.')
            && self
                .ctx
                .elided_includes
                .first()
                .is_some_and(|&at| at <= span.start);
        if self.ctx.workspace_class_listing_opaque
            || self.class_loaded_earlier(raw)
            || self.imports().has_assembly_import()
            || self.tried_a_shipped_namespace(raw)
            || self.tried_an_external_package(raw)
            || unseen_include
        {
            UnresolvedReason::External
        } else {
            self.absent_reason(name)
        }
    }

    /// The reason a **searched-for and not found** cross-file name gets.
    ///
    /// [`UnresolvedReason::AbsentFromWorkspace`] normally — an index was
    /// attached, it looked, and nothing supplies the name. Two carve-outs answer
    /// [`UnresolvedReason::External`] instead, because in both the search was
    /// never in a position to succeed and "absent from the workspace" would be a
    /// claim nobody could make:
    ///
    /// * an index with **no configured search path**, which answers `NotFound` to
    ///   everything without having looked anywhere;
    /// * a name in a **reserved system namespace** — see
    ///   [`is_system_namespace`].
    ///
    /// Both live here rather than in a rule. A rule asking about path
    /// configuration, or carrying a list of vendor namespaces, would be a rule
    /// knowing things about the workspace that the resolver already knows — and
    /// every consumer would need its own copy.
    fn absent_reason(&self, name: &OxablAtom) -> UnresolvedReason {
        if self.ctx.index_searches_paths && !is_system_namespace(name) {
            UnresolvedReason::AbsentFromWorkspace
        } else {
            UnresolvedReason::External
        }
    }

    /// Ask the index about one candidate spelling. `None` means "keep looking";
    /// `Some` is an answer the search must stop on.
    fn try_indexed_class(&mut self, name: &IndexName, use_span: VirtualSpan) -> Option<TypeLookup> {
        // Copied out so no borrow of `self` is held across the synthesis below.
        if !self.ctx.index_loaded {
            return None;
        }
        let index = self.ctx.index;
        match index.class(name) {
            IndexAnswer::Found(descriptor) => Some(TypeLookup::Indexed(self.indexed_class_symbol(
                name,
                descriptor.kind,
                descriptor.file,
                use_span,
            ))),
            // No file on the configured paths spells the name this way; another
            // candidate spelling still might.
            IndexAnswer::NotFound => None,
            IndexAnswer::Unusable => {
                self.cross_file_mut().last_unusable = Some(name.clone());
                Some(TypeLookup::Unusable)
            }
            IndexAnswer::Unknowable => Some(TypeLookup::Unknowable),
        }
    }

    /// Record what one class-naming site resolved to, for the dependency edge
    /// set: a link for a workspace class, a gap for one the workspace lacks.
    ///
    /// Bookkeeping only, like the chain walk's record — no rule reads it. Three
    /// answers record nothing: a class this file declares is no dependency, an
    /// `External` (`FROM ASSEMBLY`) or unlooked-for name is not the workspace's to
    /// supply, and neither is a miss in a namespace the AVM ships.
    /// The type of a `DEFINE ... EVENT ... DELEGATE` statement, a class name
    /// like any other.
    fn resolve_delegate_type(&mut self, delegate: Identifier, scope: ScopeId) {
        let authored = self.ctx.pools.ident(delegate);
        let site = identifier_span(&delegate);
        let lookup = self.resolve_type_name(authored, scope, site);
        self.note_class_site(authored, lookup, site);
        if let TypeLookup::NotFound = lookup {
            self.record_unresolved_declared_type(authored, site, TypeSearch::Exact);
        }
    }

    fn note_class_site(&mut self, raw: &str, lookup: TypeLookup, site: VirtualSpan) {
        self.note_class_site_at(raw, lookup, site, Some(site));
    }

    /// [`Self::note_class_site`] with the navigation site apart from the
    /// dependency site: a declared type is recorded at the declared name.
    fn note_class_site_at(
        &mut self,
        raw: &str,
        lookup: TypeLookup,
        site: VirtualSpan,
        navigation: Option<VirtualSpan>,
    ) {
        if self.ctx.record_sites
            && let Some(navigation) = navigation
        {
            self.note_type_site(raw, lookup, navigation);
        }
        let (name, outcome) = match lookup {
            TypeLookup::Indexed(sym) => {
                let Some(file) = self
                    .cross_file()
                    .and_then(|cf| cf.indexed_class_file.get(&sym))
                    .copied()
                else {
                    return;
                };
                (
                    self.symbols.get(sym).name.clone(),
                    ClassLookup::Linked(file),
                )
            }
            TypeLookup::NotFound if self.tried_a_shipped_namespace(raw) => return,
            TypeLookup::NotFound => (self.class_miss_key(raw), ClassLookup::Absent),
            TypeLookup::Unusable => {
                let Some(name) = self.note_unusable_class(raw) else {
                    return;
                };
                (name, ClassLookup::Unusable)
            }
            TypeLookup::Unknowable => (self.class_miss_key(raw), ClassLookup::Unknowable),
            TypeLookup::Local(_)
            | TypeLookup::Builtin(_)
            | TypeLookup::BuiltinSure(_)
            | TypeLookup::Dotnet(_)
            | TypeLookup::External
            | TypeLookup::NotLooked => return,
        };
        self.symbols.record_class_lookup(&name, outcome);
        self.symbols.record_class_site(&name, site);
    }

    /// [`Self::note_class_site`] for a name not yet looked up: the scope tree
    /// first, so a class this file declares is never asked of the index (which
    /// answers `Unusable` for the analysed file itself), then the workspace.
    ///
    /// Gated before the scope-tree probe, so a run with no index attached pays
    /// nothing per declaration.
    fn note_class_name(&mut self, raw: &str, scope: ScopeId, site: VirtualSpan) {
        if !self.ctx.index_loaded {
            return;
        }
        let lookup = self.resolve_type_name(raw, scope, site);
        self.note_class_site(raw, lookup, site);
    }

    /// [`Self::note_class_name`] for a declared type, where the parser may have
    /// read a built-in type as a class name. `AS cha` and `AS WIDGET` abbreviate
    /// types the lexer has no entry for, and `AS CLASS NO-UNDO` leaves a keyword
    /// where the name should be. Such a name is recorded only when a workspace
    /// class answers to it: a miss says more about the parser's reading than about
    /// the workspace.
    fn note_declared_class_at(
        &mut self,
        raw: &str,
        scope: ScopeId,
        site: VirtualSpan,
        search: TypeSearch,
    ) {
        if !self.ctx.index_loaded {
            return;
        }
        let lookup = self.resolve_type_name(raw, scope, site);
        if lookup == TypeLookup::NotFound && could_be_builtin_type(raw) {
            return;
        }
        if lookup == TypeLookup::NotFound {
            self.record_unresolved_declared_type(raw, site, search);
        }
        let navigation = if self.ctx.record_sites {
            self.declared_type_name(raw, site, search)
        } else {
            None
        };
        self.note_class_site_at(raw, lookup, site, navigation);
    }

    /// Record an unresolved declared class type for `undefined-symbol` when
    /// `search` gives its span in the expanded text.
    fn record_unresolved_declared_type(
        &mut self,
        raw: &str,
        site: VirtualSpan,
        search: TypeSearch,
    ) {
        let type_span = match search {
            TypeSearch::Range(from, to) => self.find_type_span(raw, from, to),
            TypeSearch::Exact => (site.start < site.end).then_some(Span {
                start: site.start,
                end: site.end,
            }),
            TypeSearch::Silent => None,
        };
        let Some(type_span) = type_span else {
            return;
        };
        let atom = fold_atom(raw);
        let reason = self.absent_type_reason_at(raw, &atom, type_span);
        if reason == UnresolvedReason::AbsentFromWorkspace {
            self.symbols.record_unresolved_type(UnresolvedTypeRef {
                name: raw.to_string(),
                span: type_span,
                reason,
            });
        }
    }

    /// Whether the statement at `span` opens with the `VAR` keyword, so its
    /// type comes before its name. A byte test: it runs for every declaration.
    fn starts_with_var(&self, span: Span) -> bool {
        if span == Span::DUMMY {
            return false;
        }
        let bytes = self.ctx.source.as_bytes();
        let start = span.start as usize;
        bytes.get(start..start + 4).is_some_and(|head| {
            head[..3].eq_ignore_ascii_case(b"var") && head[3].is_ascii_whitespace()
        })
    }

    /// Locate `raw` as a token or dotted name inside `from..to`, skipping
    /// comments and string literals.
    fn find_type_span(&self, raw: &str, from: u32, to: u32) -> Option<Span> {
        if raw.is_empty() || from >= to {
            return None;
        }
        let text = self.ctx.source;
        let to = (to as usize).min(text.len());
        let from = (from as usize).min(to);
        if from >= to || !text.is_char_boundary(from) || !text.is_char_boundary(to) {
            return None;
        }
        let is_word = |byte: u8| byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'.');
        let slice = &text[from..to];
        let mut quoted = None;
        for token in oxabl_lexer::Lexer::new(slice) {
            if token.kind == oxabl_lexer::Kind::Eof {
                break;
            }
            if token.kind == oxabl_lexer::Kind::Comment {
                continue;
            }
            // A type written as a string (`AS "ap.Base"`). A word found later
            // wins: `LABEL "Foo" AS Foo`.
            if token.kind == oxabl_lexer::Kind::StringLiteral {
                let written = slice.get(token.start as usize + 1..token.end as usize);
                let is_name = written.is_some_and(|text| {
                    text.get(..raw.len())
                        .is_some_and(|name| name.eq_ignore_ascii_case(raw))
                        && text[raw.len()..].starts_with(['"', '\''])
                });
                if is_name && quoted.is_none() {
                    let start = from + token.start as usize + 1;
                    quoted = Some(Span {
                        start: u32::try_from(start).ok()?,
                        end: u32::try_from(start + raw.len()).ok()?,
                    });
                }
                continue;
            }
            let start = token.start as usize;
            let end = start + raw.len();
            let Some(candidate) = slice.get(start..end) else {
                continue;
            };
            if !candidate.eq_ignore_ascii_case(raw) {
                continue;
            }
            let before = start.checked_sub(1).map(|i| slice.as_bytes()[i]);
            let after = slice.as_bytes().get(end).copied();
            let dotted_continuation = after == Some(b'.')
                && slice
                    .as_bytes()
                    .get(end + 1)
                    .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_');
            let bounded = !before.is_some_and(is_word)
                && !dotted_continuation
                && !after.is_some_and(|byte| is_word(byte) && byte != b'.');
            if bounded {
                return Some(Span {
                    start: u32::try_from(from + start).ok()?,
                    end: u32::try_from(from + end).ok()?,
                });
            }
        }
        quoted
    }

    /// Where the declared type `raw` is written, for navigation: the declared
    /// type carries no span of its own. `search` knows the side of `site` it is
    /// on: a `VAR` and a method write the type before the name, and a type
    /// argument is its own site.
    fn declared_type_name(
        &self,
        raw: &str,
        site: VirtualSpan,
        search: TypeSearch,
    ) -> Option<VirtualSpan> {
        match search {
            TypeSearch::Range(from, to) => self
                .find_type_span(raw, from, to)
                .map(|span| VirtualSpan::new(span.start, span.end)),
            TypeSearch::Exact => Some(site),
            TypeSearch::Silent => self.type_name_after(raw, site),
        }
    }

    /// Where the type `raw` is first written after `name`, comments skipped.
    fn type_name_after(&self, raw: &str, name: VirtualSpan) -> Option<VirtualSpan> {
        const WINDOW: usize = 4096;
        let text = self.ctx.source;
        let mut to = text.len().min(name.end as usize + WINDOW);
        while !text.is_char_boundary(to) {
            to -= 1;
        }
        let span = self.find_type_span(raw, name.end, u32::try_from(to).ok()?)?;
        Some(VirtualSpan::new(span.start, span.end))
    }

    /// [`Self::note_class_name`] for every class a declared type names — both
    /// arms of a `&IF` type included, since either may be the one compiled, and
    /// the arguments of a generic type.
    fn note_data_type_at(
        &mut self,
        data_type: &DataType,
        scope: ScopeId,
        site: VirtualSpan,
        search: TypeSearch,
    ) {
        if !self.ctx.index_loaded {
            return;
        }
        match data_type {
            DataType::Class(name) if is_builtin_type_name(name) => {}
            DataType::Class(name) => self.note_declared_class_at(name, scope, site, search),
            DataType::Generic(generic) => {
                if !is_builtin_type_name(&generic.class) {
                    self.note_declared_class_at(&generic.class, scope, site, search);
                }
                let arg_search = if matches!(search, TypeSearch::Silent) {
                    TypeSearch::Silent
                } else {
                    TypeSearch::Exact
                };
                self.note_type_arguments(&generic.arguments, scope, arg_search);
            }
            DataType::PreprocIf(pif) => {
                for branch in std::iter::once(&pif.then_branch)
                    .chain(pif.elseif_branches.iter().map(|(_, b)| b))
                    .chain(&pif.else_branch)
                {
                    self.note_data_type_at(branch, scope, site, TypeSearch::Silent);
                }
            }
            _ => {}
        }
    }

    /// [`Self::note_declared_class_at`] for each class a generic type's
    /// arguments name, at the span of the name. An argument is read through the
    /// file's imports like any other class name.
    fn note_type_arguments(
        &mut self,
        arguments: &TypeArguments,
        scope: ScopeId,
        search: TypeSearch,
    ) {
        for argument in &arguments.0 {
            let name = &argument.name;
            self.note_declared_class_at(
                self.ctx.pools.ident(*name),
                scope,
                identifier_span(name),
                search,
            );
            self.note_type_arguments(&argument.arguments, scope, search);
        }
    }

    /// The name an [`TypeLookup::Unusable`] class site is recorded under, with the
    /// located file noted for the edge set, which reports a located class as a
    /// dependency as well as a gap. `None` when the located file is the one being
    /// analysed: no dependency, and no gap either.
    fn note_unusable_class(&mut self, raw: &str) -> Option<OxablAtom> {
        let candidate = self
            .cross_file()
            .and_then(|cf| cf.unusable_candidates.get(raw))
            .cloned();
        let Some(candidate) = candidate else {
            return Some(self.class_miss_key(raw));
        };
        let name = candidate.as_atom().clone();
        if self.symbols.unusable_class_file(&name).is_none() {
            match self.ctx.index.located(LocateKind::Class, &candidate) {
                Located::Itself => return None,
                Located::In(file) => self.symbols.record_unusable_class_file(&name, file),
                Located::Nowhere => {}
            }
        }
        Some(name)
    }

    /// The name a class that did not resolve is reported under: the qualified
    /// name an explicit `USING` maps a bare name to, since that is the one class
    /// the file can mean, and otherwise the name as written, folded.
    fn class_miss_key(&self, raw: &str) -> OxablAtom {
        miss_key(&self.imports(), raw)
    }

    /// The synthesized `Types` symbol for an indexed class, minted on first
    /// reference and shared by every later one.
    ///
    /// [`Symbol::synthesized`] carries the conventions — notably that the symbol
    /// goes in the symbol table only, so ordinary name resolution cannot stumble
    /// onto a workspace class that no `USING` imported.
    fn indexed_class_symbol(
        &mut self,
        name: &IndexName,
        kind: ClassKind,
        file: IndexedFileId,
        use_span: VirtualSpan,
    ) -> SymbolId {
        if let Some(sym) = self
            .cross_file()
            .and_then(|cf| cf.synth_classes.get(name))
            .copied()
        {
            return sym;
        }
        let sym = self.symbols.insert(Symbol::synthesized(
            name.as_atom().clone(),
            NamespaceId::Types,
            match kind {
                ClassKind::Class | ClassKind::Enum => SymbolKind::Class,
                ClassKind::Interface => SymbolKind::Interface,
            },
            use_span,
        ));
        self.symbols.record_indexed_class_name(sym, name.clone());
        let cf = self.cross_file_mut();
        cf.synth_classes.insert(name.clone(), sym);
        cf.indexed_class_of.insert(sym, name.clone());
        cf.indexed_class_file.insert(sym, file);
        if self.ctx.record_sites {
            self.symbols.record_class_file(sym, file);
        }
        // The class's own header, recorded on the symbol the same way a local
        // header's is. Needed the moment a cross-file class became a real
        // `ResolvedType::Class`: `coercion::ClassLattice` climbs from a value's
        // class through `SymbolTable::supertypes`, so a synthesized class with no
        // entry looks like a class that inherits nothing — and a subclass assigned
        // into its parent-typed variable reads as a mismatch. That would be a
        // false positive minted by attaching an index, on the one shape
        // inheritance widening exists to allow.
        //
        // Every supertype span points at the *use site* in this file, since the
        // header is in another one and no span of it is available here. That is
        // what the spans are for anyway — a diagnostic about an unresolvable
        // parent must underline something the reader can see.
        if let IndexAnswer::Found(descriptor) = self.ctx.index.class(name) {
            let refs = |names: &[IndexName]| -> Vec<SupertypeRef> {
                names
                    .iter()
                    .map(|n| SupertypeRef {
                        name: n.clone(),
                        name_span: use_span,
                    })
                    .collect()
            };
            let inherits = descriptor.inherits.as_ref().map(|n| SupertypeRef {
                name: n.clone(),
                name_span: use_span,
            });
            let implements = refs(&descriptor.implements);
            // Nothing recorded when the header named nothing, which is what keeps
            // "declares no parent" distinguishable from "declares one that
            // resolved to nothing".
            if inherits.is_some() || !implements.is_empty() {
                self.symbols.record_supertypes(
                    sym,
                    Supertypes {
                        inherits,
                        implements,
                    },
                );
            }
            let mut resolved = Vec::new();
            for parent in descriptor.inherits.iter().chain(&descriptor.implements) {
                let lookup = self.search_in_imports(
                    (parent.as_written(), Some(parent)),
                    &descriptor.imports,
                    true,
                    use_span,
                );
                match lookup {
                    TypeLookup::Local(parent)
                    | TypeLookup::Indexed(parent)
                    | TypeLookup::BuiltinSure(parent) => {
                        if !resolved.contains(&parent) {
                            resolved.push(parent);
                        }
                    }
                    TypeLookup::Builtin(_) => self.symbols.record_incomplete_chain(sym),
                    TypeLookup::Dotnet(_) | TypeLookup::External => {}
                    TypeLookup::NotFound | TypeLookup::Unusable | TypeLookup::Unknowable => {
                        self.symbols.record_incomplete_chain(sym)
                    }
                    // No index: nothing was searched, and a single-file
                    // analysis keeps its answer.
                    TypeLookup::NotLooked => {}
                }
            }
            self.symbols.record_resolved_supertypes(sym, resolved);
        }
        sym
    }

    /// Walk the program once to find declarations with `DataType::Class(name)`
    /// and upgrade their symbol's `data_type` from `ResolvedType::Unknown` to
    /// `ResolvedType::Class(SymbolId)` when `name` resolves in the local
    /// `Types` namespace. Class names that don't resolve locally are
    /// `External` (cross-file or USING-imported) and stay `Unknown` — the
    /// type-check pass treats `Unknown` as the lattice bottom.
    fn upgrade_class_types(&mut self, program: StmtList) {
        self.upgrade_class_decls(program);
        self.resolve_local_method_params();
    }

    /// Resolve the class names of each local method's parameter list in the
    /// scope that declares the method.
    fn resolve_local_method_params(&mut self) {
        for (sym, decls) in self.symbols.methods_with_param_decls() {
            let symbol = self.symbols.get(sym);
            let (scope, span) = (symbol.declared_in, symbol.name_span);
            let params = crate::signature::call_params(&decls, |name| {
                match self.resolve_type_name(name.as_written(), scope, span) {
                    TypeLookup::Local(class)
                    | TypeLookup::Indexed(class)
                    | TypeLookup::BuiltinSure(class) => ResolvedType::Class(class),
                    TypeLookup::Builtin(_)
                    | TypeLookup::Dotnet(_)
                    | TypeLookup::External
                    | TypeLookup::NotFound
                    | TypeLookup::Unusable
                    | TypeLookup::Unknowable
                    | TypeLookup::NotLooked => ResolvedType::Unknown,
                }
            });
            self.symbols.record_method_params(sym, params.into());
        }
    }

    fn upgrade_class_decls(&mut self, program: StmtList) {
        if !self.symbols.has_class_typed_decl() {
            return;
        }
        let mut decls: Vec<ClassTypedDecl> = Vec::new();
        self.collect_class_upgrades(self.ctx.pools.stmts(program), ScopeId::ROOT, &mut decls);
        for decl in decls {
            match decl {
                ClassTypedDecl::Local(sid, rt) => self.symbols.get_mut(sid).data_type = Some(rt),
                ClassTypedDecl::Catch(sid, scope, raw) => {
                    let span = self.symbols.get(sid).name_span;
                    let lookup = self.resolve_type_name(raw, scope, span);
                    self.upgrade_builtin_decl(sid, lookup);
                }
                // A class only the workspace knows. Written into `data_type`
                // exactly as the local branch above does: the declaration's type
                // *is* that class, and holding the link in a side map instead was
                // the valve that kept the type lattice from learning it.
                ClassTypedDecl::Foreign(sid, name, span) => {
                    match self.resolve_type_in_workspace(name, span) {
                        TypeLookup::Indexed(class) => {
                            self.symbols.get_mut(sid).data_type = Some(ResolvedType::Class(class));
                        }
                        // A sure answer types the declaration as the built-in class. An answer
                        // that is not sure leaves `Unknown`. Both record the class, which code
                        // completion reads.
                        lookup @ (TypeLookup::Builtin(_) | TypeLookup::BuiltinSure(_)) => {
                            self.upgrade_builtin_decl(sid, lookup)
                        }
                        // The declaration keeps `Unknown`; member access through
                        // it reads the member from the catalog.
                        TypeLookup::Dotnet(id) => {
                            self.symbols.dotnet_facts_mut().record_declared(sid, id)
                        }
                        // Nothing to link. The declaration keeps `Unknown`,
                        // which is what it has today, and a member access
                        // through it stays unresolved.
                        TypeLookup::Local(_)
                        | TypeLookup::External
                        | TypeLookup::NotFound
                        | TypeLookup::Unusable
                        | TypeLookup::Unknowable
                        | TypeLookup::NotLooked => {}
                    }
                }
            }
        }
    }

    /// The declaration `sid` is typed with the answer `lookup`. A built-in type is recorded for
    /// code completion, and a sure answer also types the declaration.
    fn upgrade_builtin_decl(&mut self, sid: SymbolId, lookup: TypeLookup) {
        match lookup {
            TypeLookup::Builtin(ty) => self.symbols.record_builtin_type(sid, ty),
            TypeLookup::BuiltinSure(class) => {
                if let Some(ty) = self.symbols.builtin_class(class) {
                    self.symbols.record_builtin_type(sid, ty);
                }
                self.symbols.get_mut(sid).data_type = Some(ResolvedType::Class(class));
            }
            _ => {}
        }
    }

    fn collect_class_upgrades(
        &self,
        stmts: &[StmtId],
        scope: ScopeId,
        out: &mut Vec<ClassTypedDecl<'a>>,
    ) {
        let pools = self.ctx.pools;
        for &id in stmts {
            let stmt = pools.stmt(id);
            let upgrade = match &stmt.kind {
                StatementKind::VariableDeclaration {
                    name,
                    type_source: TypeSource::Explicit(data_type),
                    ..
                }
                | StatementKind::DefineParameter {
                    param_type:
                        ParameterType::Variable {
                            name,
                            type_source: TypeSource::Explicit(data_type),
                            ..
                        },
                    ..
                } => data_type
                    .class_name()
                    .and_then(|class_name| self.class_upgrade(class_name, scope, name)),
                StatementKind::Property(def) if def.extent.is_none() => def
                    .data_type
                    .class_name()
                    .and_then(|class_name| self.class_upgrade(class_name, scope, &def.name)),
                StatementKind::Function {
                    name, return_type, ..
                } => return_type.class_name().and_then(|class_name| {
                    self.class_upgrade_in_ns(class_name, scope, NamespaceId::Functions, name)
                }),
                StatementKind::Catch {
                    error_var,
                    error_type,
                    ..
                } => self
                    .find_child_scope(scope, stmt.id, ScopeKind::Catch)
                    .and_then(|cs| {
                        let sym = self
                            .tree
                            .get(cs)
                            .get_in(NamespaceId::Values, self.fid(error_var)?)?;
                        Some(ClassTypedDecl::Catch(sym, scope, error_type.as_str()))
                    }),
                // Each declaration of an overload set is its own symbol, found
                // by its declaration node rather than by its name.
                StatementKind::Method {
                    name,
                    return_type: Some(return_type),
                    extent: None,
                    ..
                } => return_type.class_name().and_then(|class_name| {
                    let anchor = self
                        .tree
                        .get(scope)
                        .get_in(NamespaceId::Functions, self.fid(name)?)?;
                    let decl_sym = self
                        .symbols
                        .method_overloads(anchor)
                        .unwrap_or(std::slice::from_ref(&anchor))
                        .iter()
                        .copied()
                        .find(|s| self.symbols.get(*s).declaration == stmt.id)?;
                    self.class_upgrade_of(class_name, scope, decl_sym, name)
                }),
                _ => None,
            };
            out.extend(upgrade);
            // Recurse into body-bearing scopes so nested declarations also
            // get upgraded. The correct scope for body resolution is the
            // child scope declare created.
            match &stmt.kind {
                StatementKind::Procedure { body, .. } => {
                    if let Some(ps) = self.find_child_scope(scope, stmt.id, ScopeKind::Procedure) {
                        self.collect_class_upgrades(pools.stmts(*body), ps, out);
                    }
                }
                StatementKind::Function { body, .. } => {
                    if let Some(fs) = self.find_child_scope(scope, stmt.id, ScopeKind::Function) {
                        self.collect_class_upgrades(pools.stmts(*body), fs, out);
                    }
                }
                StatementKind::Class { body, .. } => {
                    if let Some(cs) = self.find_child_scope(scope, stmt.id, ScopeKind::Class) {
                        self.collect_class_upgrades(pools.stmts(*body), cs, out);
                    }
                }
                StatementKind::Interface { body, .. } => {
                    if let Some(is_) = self.find_child_scope(scope, stmt.id, ScopeKind::Interface) {
                        self.collect_class_upgrades(pools.stmts(*body), is_, out);
                    }
                }
                StatementKind::Method {
                    parameters, body, ..
                } => {
                    if let Some(ms) = self.find_child_scope(scope, stmt.id, ScopeKind::Method) {
                        self.collect_class_upgrades(pools.stmts(*parameters), ms, out);
                        self.collect_class_upgrades(pools.stmts(*body), ms, out);
                    }
                }
                StatementKind::Constructor {
                    parameters, body, ..
                } => {
                    if let Some(cs) = self.find_child_scope(scope, stmt.id, ScopeKind::Constructor)
                    {
                        self.collect_class_upgrades(pools.stmts(*parameters), cs, out);
                        self.collect_class_upgrades(pools.stmts(*body), cs, out);
                    }
                }
                StatementKind::Destructor { body } => {
                    if let Some(ds) = self.find_child_scope(scope, stmt.id, ScopeKind::Destructor) {
                        self.collect_class_upgrades(pools.stmts(*body), ds, out);
                    }
                }
                StatementKind::Do { body, .. } | StatementKind::Repeat { body, .. } => {
                    if let Some(bs) = self.find_child_scope(scope, stmt.id, ScopeKind::Block) {
                        self.collect_class_upgrades(pools.stmts(*body), bs, out);
                    }
                }
                StatementKind::ForEach { body, .. } => {
                    if let Some(bs) = self.find_child_scope(scope, stmt.id, ScopeKind::Block) {
                        self.collect_class_upgrades(pools.stmts(*body), bs, out);
                    }
                }
                StatementKind::Catch { body, .. } => {
                    if let Some(cs) = self.find_child_scope(scope, stmt.id, ScopeKind::Catch) {
                        self.collect_class_upgrades(pools.stmts(*body), cs, out);
                    }
                }
                StatementKind::Finally { body } => {
                    if let Some(fs) = self.find_child_scope(scope, stmt.id, ScopeKind::Finally) {
                        self.collect_class_upgrades(pools.stmts(*body), fs, out);
                    }
                }
                StatementKind::Block(body) | StatementKind::VariableDeclarationList(body) => {
                    self.collect_class_upgrades(pools.stmts(*body), scope, out);
                }
                StatementKind::If {
                    then_branch,
                    else_branch,
                    ..
                } => {
                    self.collect_class_upgrades(std::slice::from_ref(then_branch), scope, out);
                    if let Some(eb) = else_branch {
                        self.collect_class_upgrades(std::slice::from_ref(eb), scope, out);
                    }
                }
                StatementKind::Case {
                    when_branches,
                    otherwise,
                    ..
                } => {
                    for wb in when_branches {
                        self.collect_class_upgrades(pools.stmts(wb.body), scope, out);
                    }
                    if let Some(o) = otherwise {
                        self.collect_class_upgrades(pools.stmts(*o), scope, out);
                    }
                }
                StatementKind::Label { body, .. } => {
                    self.collect_class_upgrades(std::slice::from_ref(body), scope, out);
                }
                StatementKind::PreprocIf(pif) => {
                    self.collect_class_upgrades(pools.stmts(pif.then_branch), scope, out);
                    for (_, br) in &pif.elseif_branches {
                        self.collect_class_upgrades(pools.stmts(*br), scope, out);
                    }
                    if let Some(eb) = &pif.else_branch {
                        self.collect_class_upgrades(pools.stmts(*eb), scope, out);
                    }
                }
                _ => {}
            }
        }
    }

    fn class_upgrade(
        &self,
        class_name: &'a str,
        scope: ScopeId,
        decl_name: &Identifier,
    ) -> Option<ClassTypedDecl<'a>> {
        self.class_upgrade_in_ns(class_name, scope, NamespaceId::Values, decl_name)
    }

    fn class_upgrade_in_ns(
        &self,
        class_name: &'a str,
        scope: ScopeId,
        decl_ns: NamespaceId,
        decl_name: &Identifier,
    ) -> Option<ClassTypedDecl<'a>> {
        let decl_name_id = self.fid(decl_name)?;
        // A definition inside a `DO` or `FOR` block is bound in its routine.
        let bound_in = self.tree.var_binding_scope(scope);
        let decl_sym = self.tree.get(bound_in).get_in(decl_ns, decl_name_id)?;
        self.class_upgrade_of(class_name, scope, decl_sym, decl_name)
    }

    fn class_upgrade_of(
        &self,
        class_name: &'a str,
        scope: ScopeId,
        decl_sym: SymbolId,
        decl_name: &Identifier,
    ) -> Option<ClassTypedDecl<'a>> {
        // Only in play if still Unknown.
        if !matches!(
            self.symbols.get(decl_sym).data_type.as_ref(),
            Some(ResolvedType::Unknown)
        ) {
            return None;
        }
        if let Some(class_sym) = self
            .tree
            .resolve_name(scope, NamespaceId::Types, class_name)
        {
            return Some(ClassTypedDecl::Local(
                decl_sym,
                ResolvedType::Class(class_sym),
            ));
        }
        // No such class in this file. The workspace index or the built-in
        // catalog may still have it, and that is worth recording *because* a
        // member access through this declaration needs to know its class. With
        // no index only a built-in type can answer.
        Some(ClassTypedDecl::Foreign(
            decl_sym,
            class_name,
            identifier_span(decl_name),
        ))
    }

    fn walk_block(&mut self, stmts: StmtList, scope: ScopeId) {
        let pools = self.ctx.pools;
        for stmt in pools.stmt_iter(stmts) {
            self.ctx.index.checkpoint();
            self.walk_statement(stmt, scope);
        }
    }

    /// Without a schema there is no record to name, so the statement is walked
    /// at once.
    #[inline(always)]
    fn walk_statement(&mut self, stmt: &Statement, scope: ScopeId) {
        if self.ctx.schema_loaded {
            self.walk_record_statement(stmt, scope);
        } else {
            self.walk_statement_parts(stmt, scope);
        }
    }

    #[inline(never)]
    fn walk_record_statement(&mut self, stmt: &Statement, scope: ScopeId) {
        // Before the walk: the records that the statement itself uses do not
        // yet count for a bare name of its frame.
        self.note_named_fields(stmt, scope);
        if matches!(
            stmt.kind,
            StatementKind::Procedure { .. }
                | StatementKind::Function { .. }
                | StatementKind::Method { .. }
                | StatementKind::Constructor { .. }
                | StatementKind::Destructor { .. }
        ) {
            self.in_record_routine(|walker| walker.walk_scoped_statement(stmt, scope));
        } else {
            self.walk_scoped_statement(stmt, scope);
        }
    }

    fn walk_scoped_statement(&mut self, stmt: &Statement, scope: ScopeId) {
        if self.ctx.schema.is_multi() {
            self.walk_bound_statement(stmt, scope);
        } else {
            self.walk_statement_parts(stmt, scope);
        }
    }

    /// [`Self::walk_statement`] with two or more databases, where the default
    /// buffers of a unit and of a block decide what a name is.
    fn walk_bound_statement(&mut self, stmt: &Statement, scope: ScopeId) {
        self.in_main_block = self.tree.var_binding_scope(scope) == ScopeId::ROOT;
        let pools = self.ctx.pools;
        let Some(driver) = self.driver() else {
            return self.walk_statement_parts(stmt, scope);
        };
        let outer = driver.at;
        let scoping = driver.enter(stmt, &pools.stmts);
        self.walk_statement_parts(stmt, scope);
        // A block statement read its header before its body.
        if matches!(
            stmt.kind,
            StatementKind::ForEach { .. } | StatementKind::Do { .. } | StatementKind::Repeat { .. }
        ) {
            self.read_ranges(stmt.span, stmt.span.end, scope);
        } else {
            self.read_operands(stmt, stmt.span.end, scope);
        }
        if let Some(driver) = self.driver() {
            driver.leave(scoping, stmt.span.end);
            driver.at = outer;
        }
    }

    fn walk_statement_parts(&mut self, stmt: &Statement, scope: ScopeId) {
        if let Some(tail) = &stmt.skipped_tail {
            self.credit_unmodelled_names(&tail.names, scope);
            if self.ctx.schema_loaded {
                for id in &tail.names {
                    self.note_skipped_table(self.ctx.pools.ident(*id), id.span, scope);
                }
            }
            self.note_unmodelled_span(tail.span);
            for span in &tail.dropped {
                self.note_unmodelled_span(*span);
            }
            // A class-shaped run in the tail starts with a harvested name, so
            // the first name bounds the scan.
            if let Some(first) = tail.names.first() {
                let span = Span {
                    start: first.span.start,
                    end: if tail.span == Span::DUMMY {
                        stmt.span.end
                    } else {
                        tail.span.end
                    },
                };
                self.note_unmodelled_class_runs(span, scope);
            }
        }
        match &stmt.kind {
            // ---- Declarations with initializers --------------------------
            StatementKind::VariableDeclaration {
                name,
                type_source,
                initial_value,
                ..
            } => {
                match type_source {
                    TypeSource::Explicit(dt) => {
                        let var_list = self.lazy.as_ref().and_then(|lazy| lazy.var_list);
                        let search = if let Some(list_start) = var_list {
                            TypeSearch::Range(list_start, name.span.start)
                        } else if self.starts_with_var(stmt.span) {
                            TypeSearch::Range(stmt.span.start, name.span.start)
                        } else {
                            search_after(name.span, stmt.span, self.ctx.source.len())
                        };
                        self.note_data_type_at(dt, scope, identifier_span(name), search);
                    }
                    TypeSource::Like { source } => self.note_like_source(source, scope, false),
                }
                if let Some(e) = *initial_value {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            StatementKind::DefineParameter { param_type, .. } => {
                // Only the buffer shape names a table; every other parameter
                // shape declares and reads nothing here.
                match param_type {
                    ParameterType::Buffer { name, target } => {
                        self.credit_buffer_target(name, target, scope);
                    }
                    ParameterType::Variable {
                        name,
                        type_source: TypeSource::Explicit(dt),
                        ..
                    } => self.note_data_type_at(
                        dt,
                        scope,
                        identifier_span(name),
                        search_after(name.span, stmt.span, self.ctx.source.len()),
                    ),
                    ParameterType::Variable {
                        type_source: TypeSource::Like { source },
                        ..
                    } => self.note_like_source(source, scope, false),
                    ParameterType::Handle {
                        kind: HandleParamKind::Table,
                        name,
                        ..
                    } => self.note_named_table(name, scope, false),
                    ParameterType::Handle {
                        kind: HandleParamKind::Dataset,
                        name,
                        ..
                    } => self.note_named_dataset(name, scope),
                    _ => {}
                }
            }
            StatementKind::DefineTempTable(def) => {
                let oxabl_ast::TempTableDef {
                    name,
                    like_table,
                    fields,
                    indexes,
                    ..
                } = &**def;
                if let Some(table) = like_table {
                    self.note_like_source(table, scope, true);
                    if self.ctx.schema.is_multi() {
                        self.link_temp_table_to_bound_table(name, table, scope);
                    }
                    self.note_index_fields(name, indexes, scope);
                }
                for f in fields {
                    match &f.type_source {
                        TypeSource::Explicit(dt) => self.note_data_type_at(
                            dt,
                            scope,
                            identifier_span(&f.name),
                            search_after(f.name.span, stmt.span, self.ctx.source.len()),
                        ),
                        TypeSource::Like { source } => self.note_like_source(source, scope, false),
                    }
                    if let Some(init) = f.initial_value {
                        for &e in self.ctx.pools.exprs(init) {
                            self.walk_expression(e, scope, AccessMode::Read);
                        }
                    }
                }
            }
            StatementKind::DefineBuffer { name, target, .. } => {
                let (BufferTarget::Table(t) | BufferTarget::TempTable(t)) = target;
                self.credit_buffer_target(name, t, scope);
            }
            StatementKind::DefineDataset(def) => {
                let oxabl_ast::DatasetDef {
                    buffers,
                    data_relations,
                    parent_id_relations,
                    ..
                } = &**def;
                self.note_relation_fields(data_relations, parent_id_relations, scope);
                let relation_buffers = data_relations
                    .iter()
                    .flat_map(|r| [&r.parent_buffer, &r.child_buffer])
                    .chain(
                        parent_id_relations
                            .iter()
                            .flat_map(|r| [&r.parent_buffer, &r.child_buffer]),
                    );
                for buffer in buffers.iter().chain(relation_buffers) {
                    self.note_named_table(buffer, scope, true);
                }
            }
            StatementKind::DefineDataSource { source_buffers, .. } => {
                for buffer in source_buffers {
                    self.resolve_record_ident(
                        &buffer.name,
                        scope,
                        &[NamespaceId::Buffers, NamespaceId::Tables],
                        AccessMode::Read,
                    );
                    if let Some(DataSourceKeys::Fields(keys)) = &buffer.keys {
                        for key in keys {
                            self.note_listed_field(&buffer.name, key, scope);
                        }
                    }
                }
            }
            StatementKind::DefineStream { .. } | StatementKind::DefineWidget { .. } => {}
            StatementKind::DefineFrame {
                raw_span, fields, ..
            } => {
                self.note_unmodelled_text(*raw_span, scope);
                self.note_frame_field_sources(fields, scope);
            }
            StatementKind::DefineEvent {
                delegate,
                parameters,
                ..
            } => {
                if let Some(delegate) = delegate {
                    self.resolve_delegate_type(*delegate, scope);
                }
                if let Some(ev) = self.find_child_scope(scope, stmt.id, ScopeKind::Method) {
                    self.walk_block(*parameters, ev);
                } else {
                    self.walk_block(*parameters, scope);
                }
            }
            StatementKind::Property(def) => {
                let oxabl_ast::PropertyDef {
                    name,
                    data_type,
                    get_body,
                    set_body,
                    get_parameters,
                    set_parameters,
                    is_static,
                    ..
                } = &**def;
                self.note_data_type_at(
                    data_type,
                    scope,
                    identifier_span(name),
                    search_after(name.span, stmt.span, self.ctx.source.len()),
                );
                let outer = std::mem::replace(&mut self.in_static, *is_static);
                if let Some(body) = get_body
                    && let Some(gs) = self.find_child_scope(scope, stmt.id, ScopeKind::PropertyGet)
                {
                    let span = self.scope_text(gs);
                    self.in_unit(UnitKind::GetAccessor, span, |walker| {
                        walker.walk_block(*get_parameters, gs);
                        walker.walk_block(*body, gs);
                    });
                }
                if let Some(ss) = self.find_child_scope(scope, stmt.id, ScopeKind::PropertySet) {
                    let span = self.scope_text(ss);
                    self.in_unit(UnitKind::SetAccessor, span, |walker| {
                        walker.walk_block(*set_parameters, ss);
                        if let Some(body) = set_body {
                            walker.walk_block(*body, ss);
                        }
                    });
                }
                self.in_static = outer;
            }

            // ---- Scope-opening declarations ------------------------------
            StatementKind::Procedure { body, .. } => {
                if let Some(ps) = self.find_child_scope(scope, stmt.id, ScopeKind::Procedure) {
                    self.walk_block(*body, ps);
                }
            }
            StatementKind::Function {
                name,
                return_type,
                body,
                prototype_parameters,
            } => {
                self.note_data_type_at(
                    return_type,
                    scope,
                    identifier_span(name),
                    search_after(name.span, stmt.span, self.ctx.source.len()),
                );
                // A prototype has no scope to bind them in, but the compiler
                // resolves their types all the same.
                for param in self.ctx.pools.stmt_iter(*prototype_parameters) {
                    let StatementKind::DefineParameter { param_type, .. } = &param.kind else {
                        continue;
                    };
                    match param_type {
                        ParameterType::Variable {
                            name,
                            type_source: TypeSource::Explicit(dt),
                            ..
                        } => self.note_data_type_at(
                            dt,
                            scope,
                            identifier_span(name),
                            search_after(name.span, param.span, self.ctx.source.len()),
                        ),
                        ParameterType::Variable {
                            type_source: TypeSource::Like { source },
                            ..
                        } => self.note_like_source(source, scope, false),
                        ParameterType::Buffer { target, .. } => {
                            self.note_like_source(target, scope, true)
                        }
                        ParameterType::Handle { .. } => {}
                    }
                }
                if let Some(fs) = self.find_child_scope(scope, stmt.id, ScopeKind::Function) {
                    self.walk_block(*body, fs);
                }
            }
            StatementKind::Class {
                name,
                type_parameters,
                supertype_arguments,
                body,
                ..
            } => {
                if let Some(cs) = self.find_child_scope(scope, stmt.id, ScopeKind::Class) {
                    // Remember which class we are inside so a name the scope
                    // chain cannot answer can be tried against what this class
                    // inherits. Saved and restored rather than assigned, so a
                    // nested declaration cannot leak its class outward.
                    let outer = self.current_class;
                    // Not gated on the index: a single-file run reads it too, to
                    // tell whether the class inherits a parent it never reads.
                    self.current_class = self
                        .fid(name)
                        .and_then(|fid| self.tree.resolve(scope, NamespaceId::Types, fid));
                    // An include that did not arrive in the body may declare
                    // more members.
                    if let Some(class) = self.current_class
                        && self
                            .ctx
                            .elided_includes
                            .iter()
                            .any(|&at| stmt.span.start <= at && at < stmt.span.end)
                    {
                        self.cross_file_mut().partial_local_classes.insert(class);
                    }
                    let outer_parameters =
                        std::mem::replace(&mut self.type_parameters, *type_parameters);
                    self.note_header_types(*type_parameters, *supertype_arguments, scope);
                    self.walk_block(*body, cs);
                    self.type_parameters = outer_parameters;
                    self.current_class = outer;
                }
            }
            StatementKind::Interface {
                type_parameters,
                supertype_arguments,
                body,
                ..
            } => {
                if let Some(is_) = self.find_child_scope(scope, stmt.id, ScopeKind::Interface) {
                    let outer = std::mem::replace(&mut self.type_parameters, *type_parameters);
                    self.note_header_types(*type_parameters, *supertype_arguments, scope);
                    self.walk_block(*body, is_);
                    self.type_parameters = outer;
                }
            }
            StatementKind::Method {
                name,
                return_type,
                parameters,
                body,
                is_static,
                ..
            } => {
                if let Some(rt) = return_type {
                    let search = if stmt.span != Span::DUMMY && stmt.span.start < name.span.start {
                        TypeSearch::Range(stmt.span.start, name.span.start)
                    } else {
                        TypeSearch::Silent
                    };
                    self.note_data_type_at(rt, scope, identifier_span(name), search);
                }
                if let Some(ms) = self.find_child_scope(scope, stmt.id, ScopeKind::Method) {
                    let outer = std::mem::replace(&mut self.in_static, *is_static);
                    self.walk_block(*parameters, ms);
                    self.walk_block(*body, ms);
                    self.in_static = outer;
                }
            }
            StatementKind::Constructor {
                parameters,
                body,
                is_static,
                ..
            } => {
                if let Some(cs) = self.find_child_scope(scope, stmt.id, ScopeKind::Constructor) {
                    let outer = std::mem::replace(&mut self.in_static, *is_static);
                    self.walk_block(*parameters, cs);
                    self.walk_block(*body, cs);
                    self.in_static = outer;
                }
            }
            StatementKind::Destructor { body } => {
                if let Some(ds) = self.find_child_scope(scope, stmt.id, ScopeKind::Destructor) {
                    self.walk_block(*body, ds);
                }
            }
            StatementKind::Catch {
                error_var,
                error_type,
                body,
            } => {
                if !is_builtin_type_name(error_type) {
                    self.note_declared_class_at(
                        error_type,
                        scope,
                        identifier_span(error_var),
                        search_after(error_var.span, stmt.span, self.ctx.source.len()),
                    );
                }
                if let Some(cs) = self.find_child_scope(scope, stmt.id, ScopeKind::Catch) {
                    self.walk_block(*body, cs);
                }
            }
            StatementKind::Finally { body } => {
                if let Some(fs) = self.find_child_scope(scope, stmt.id, ScopeKind::Finally) {
                    self.walk_block(*body, fs);
                }
            }

            // ---- Control-flow block statements ---------------------------
            StatementKind::Do {
                loop_var,
                from,
                to,
                by,
                while_condition,
                on_actions,
                records,
                body,
                ..
            } => {
                let bs = self
                    .find_child_scope(scope, stmt.id, ScopeKind::Block)
                    .unwrap_or(scope);
                let depth = self.record_depth();
                self.scope_header_records(*records, bs);
                self.note_block_records(stmt.span, bs);
                self.bind_header_records(stmt, *records, bs);
                self.read_strong_buffers(*records, bs);
                if let Some(counter) = loop_var {
                    // The loop assigns the counter its initial value and
                    // reads/compares it each iteration — resolve it as a use
                    // (ReadWrite) so the counter variable isn't flagged unused.
                    // Binds to the enclosing definition, or to the fallback
                    // block-scoped counter minted by the declare pass.
                    self.resolve_statement_ident(
                        counter,
                        bs,
                        &[NamespaceId::Values],
                        AccessMode::ReadWrite,
                    );
                }
                let records = self.ctx.pools.stmts.header_records(*records);
                let names = records.iter().map(|record| &record.name);
                self.with_unread_records(names, bs, |walker| {
                    let clauses = [*from, *to, *by, *while_condition];
                    let on_actions = walker.ctx.pools.exprs(*on_actions);
                    for &e in clauses.iter().flatten().chain(on_actions) {
                        walker.walk_expression(e, bs, AccessMode::Read);
                    }
                    walker.read_block_header(stmt, *body, bs);
                    walker.walk_block(*body, bs);
                });
                self.leave_record_depth(depth);
            }
            StatementKind::Repeat {
                while_condition,
                on_actions,
                records,
                body,
                ..
            } => {
                let bs = self
                    .find_child_scope(scope, stmt.id, ScopeKind::Block)
                    .unwrap_or(scope);
                let depth = self.record_depth();
                self.scope_header_records(*records, bs);
                self.note_block_records(stmt.span, bs);
                self.bind_header_records(stmt, *records, bs);
                self.read_strong_buffers(*records, bs);
                let records = self.ctx.pools.stmts.header_records(*records);
                let names = records.iter().map(|record| &record.name);
                self.with_unread_records(names, bs, |walker| {
                    let on_actions = walker.ctx.pools.exprs(*on_actions);
                    for &e in while_condition.iter().chain(on_actions) {
                        walker.walk_expression(e, bs, AccessMode::Read);
                    }
                    walker.read_block_header(stmt, *body, bs);
                    walker.walk_block(*body, bs);
                });
                self.leave_record_depth(depth);
            }
            StatementKind::ForEach {
                buffer,
                of_relation,
                where_clause,
                joins,
                on_actions,
                body,
                ..
            } => {
                let bs = self
                    .find_child_scope(scope, stmt.id, ScopeKind::Block)
                    .unwrap_or(scope);
                // The implicit FOR EACH buffer was declared by the declare
                // pass in this block scope; resolve it so `read_count` bumps.
                self.link_inherited_record(stmt.id, buffer, bs);
                if self.ctx.schema_loaded && self.ctx.schema.is_multi() {
                    self.note_for_record(stmt.id, buffer, bs);
                    for join in self.ctx.pools.stmts.join_records(*joins) {
                        self.bind_header_name(StatementForm::ForEach, &join.name, bs);
                    }
                }
                self.scope_for_records(buffer, *joins, bs);
                // The header has opened the buffer: this use opens nothing.
                self.in_place(Place::Unread, |walker| {
                    let namespaces = [NamespaceId::Buffers, NamespaceId::Tables];
                    walker.resolve_statement_ident(buffer, bs, &namespaces, AccessMode::Read);
                });
                if let Some(of) = of_relation {
                    self.at_operand(Operand::Of, |walker| {
                        walker.resolve_record_ident(
                            of,
                            bs,
                            &[NamespaceId::Buffers, NamespaceId::Tables],
                            AccessMode::Read,
                        );
                    });
                }
                let joined = self.ctx.pools.stmts.join_records(*joins);
                let records = std::iter::once(buffer).chain(joined.iter().map(|join| &join.name));
                self.with_unread_records(records, bs, |walker| {
                    if let Some(w) = *where_clause {
                        walker.at_operand(Operand::Where, |walker| {
                            walker.walk_expression(w, bs, AccessMode::Read);
                        });
                    }
                    for &e in walker.ctx.pools.exprs(*on_actions) {
                        walker.walk_expression(e, bs, AccessMode::Read);
                    }
                    // The joined records after the first are not in the AST.
                    let first_end = [Some(buffer.span), of_relation.as_ref().map(|of| of.span)]
                        .into_iter()
                        .flatten()
                        .map(|span| span.end)
                        .chain(where_clause.map(|w| walker.ctx.pools.expr(w).span.end))
                        .max()
                        .unwrap_or(stmt.span.start);
                    walker.note_record_text(after(stmt.span, first_end), bs);
                    walker.read_block_header(stmt, *body, bs);
                    walker.walk_block(*body, bs);
                });
            }
            StatementKind::Find {
                buffer,
                of,
                key_value,
                where_clause,
                ..
            } => {
                let records = [(Some(buffer), Operand::Record), (of.as_ref(), Operand::Of)];
                for (record, operand) in records {
                    let Some(record) = record else { continue };
                    self.at_operand(operand, |walker| {
                        walker.resolve_record_ident(
                            record,
                            scope,
                            &[NamespaceId::Buffers, NamespaceId::Tables],
                            AccessMode::Read,
                        );
                    });
                }
                let records = std::iter::once(buffer).chain(of.as_ref());
                self.with_unread_records(records, scope, |walker| {
                    walker.at_operand(Operand::Where, |walker| {
                        if let Some(k) = *key_value {
                            walker.walk_expression(k, scope, AccessMode::Read);
                        }
                        if let Some(w) = *where_clause {
                            walker.walk_expression(w, scope, AccessMode::Read);
                        }
                    });
                });
                // The options before the key or `WHERE` are not in the AST.
                let end = (*key_value)
                    .or(*where_clause)
                    .map_or(stmt.span.end, |e| self.ctx.pools.expr(e).span.start);
                self.note_unmodelled_text(
                    Span {
                        start: of.map_or(buffer.span.end, |of| of.span.end),
                        end,
                    },
                    scope,
                );
            }
            StatementKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                self.walk_expression(*condition, scope, AccessMode::Read);
                let then_start = self.ctx.pools.stmt(*then_branch).span.start;
                self.read_ranges(stmt.span, then_start, scope);
                self.walk_statement(self.ctx.pools.stmt(*then_branch), scope);
                if let Some(eb) = else_branch {
                    self.walk_statement(self.ctx.pools.stmt(*eb), scope);
                }
            }
            StatementKind::Case {
                expression,
                when_branches,
                otherwise,
            } => {
                self.walk_expression(*expression, scope, AccessMode::Read);
                if let Some(first) = when_branches.first() {
                    let body = self.ctx.pools.stmt_iter(first.body).next();
                    let end = body.map_or(stmt.span.end, |first| first.span.start);
                    self.read_ranges(stmt.span, end, scope);
                }
                for wb in when_branches {
                    for &v in self.ctx.pools.exprs(wb.values) {
                        self.walk_expression(v, scope, AccessMode::Read);
                    }
                    self.walk_block(wb.body, scope);
                }
                if let Some(o) = otherwise {
                    self.walk_block(*o, scope);
                }
            }
            StatementKind::Block(body) => {
                self.walk_block(*body, scope);
            }
            StatementKind::VariableDeclarationList(body) => {
                let lazy = self.lazy.get_or_insert_with(Default::default);
                lazy.var_list = (stmt.span != Span::DUMMY).then_some(stmt.span.start);
                self.walk_block(*body, scope);
                if let Some(lazy) = &mut self.lazy {
                    lazy.var_list = None;
                }
            }
            StatementKind::Label { body, .. } => {
                self.walk_statement(self.ctx.pools.stmt(*body), scope);
            }

            // ---- Trigger / preprocessor ---------------------------------
            StatementKind::On { kind } => {
                if let OnKind::UiEvent { clauses, .. } = kind {
                    // A trigger target is a read; a name that is no value (a
                    // frame field or static widget) stays silent.
                    for clause in clauses {
                        for widget in &clause.widgets {
                            self.resolve_statement_ident(
                                &widget.name,
                                scope,
                                &[NamespaceId::Values],
                                AccessMode::Read,
                            );
                            self.note_trigger_field(&widget.name, scope);
                        }
                    }
                }
                // The action block is a unit of its own, and so is the table
                // that a table event or a field event opens in it.
                let unit = trigger_unit(kind);
                if let Some((unit, _)) = unit
                    && let Some(driver) = self.driver()
                {
                    driver.enter_unit(unit, stmt.span.start);
                }
                if let OnKind::DbEvent { event, target, .. } = kind {
                    let place = match unit {
                        Some((_, Some(event))) => Place::Event(event),
                        _ => Place::Unread,
                    };
                    self.in_place(place, |walker| {
                        walker.note_trigger_table(*event, target, scope);
                    });
                }
                match kind {
                    OnKind::UiEvent { action, .. } | OnKind::DbEvent { action, .. } => match action
                    {
                        OnAction::Block(body) => {
                            let ts = self
                                .find_child_scope(scope, stmt.id, ScopeKind::Trigger)
                                .unwrap_or(scope);
                            self.in_record_routine(|walker| {
                                if let OnKind::DbEvent { event, target, .. } = kind
                                    && let Some(table) =
                                        walker.trigger_record(*event, target, scope)
                                {
                                    walker.records_in_scope().enter_strong(table);
                                }
                                let target = match kind {
                                    OnKind::DbEvent { target, .. } => Some(target),
                                    _ => None,
                                };
                                walker.with_unread_records(target, scope, |walker| {
                                    walker.walk_statement(walker.ctx.pools.stmt(*body), ts);
                                });
                            });
                            if let Some(driver) = self.driver() {
                                driver.leave_unit(stmt.span.end);
                            }
                        }
                        OnAction::PersistentRun {
                            procedure,
                            in_handle,
                            arguments,
                        } => {
                            // The name has no node of its own: the statement's
                            // id keys it, as it keys a computed `RUN` target.
                            if let PersistentRunTarget::Name(target) = procedure {
                                self.resolve_run_target(
                                    stmt.id,
                                    self.ctx.pools.name(target.name),
                                    target.span,
                                    scope,
                                    in_handle.is_some(),
                                );
                            }
                            for arg in procedure
                                .expression()
                                .into_iter()
                                .chain(*in_handle)
                                .chain(self.ctx.pools.exprs(*arguments).iter().copied())
                            {
                                self.walk_expression(arg, scope, AccessMode::Read);
                            }
                        }
                        OnAction::Revert => {}
                    },
                    OnKind::KeyRemap { .. } => {}
                }
            }
            StatementKind::TriggerProcedure(def) => {
                let event = trigger_event(def.event);
                self.in_place(Place::Event(event), |walker| {
                    walker.note_trigger_table(def.event, &def.target, scope);
                });
                if let Some(table) = self.trigger_record(def.event, &def.target, scope) {
                    self.records_in_scope().open(table);
                }
                // The record stays in scope to the end of the file.
                self.in_unread_record |= !self.ctx.schema_loaded;
                for param in def.new_value.iter().chain(&def.old_value_param) {
                    match &param.type_source {
                        TypeSource::Explicit(dt) => self.note_data_type_at(
                            dt,
                            scope,
                            identifier_span(&param.name),
                            search_after(param.name.span, stmt.span, self.ctx.source.len()),
                        ),
                        TypeSource::Like { source } => self.note_like_source(source, scope, false),
                    }
                }
            }
            StatementKind::PreprocIf(pif) => {
                self.walk_expression(pif.condition, scope, AccessMode::Read);
                self.walk_block(pif.then_branch, scope);
                for (c, br) in &pif.elseif_branches {
                    self.walk_expression(*c, scope, AccessMode::Read);
                    self.walk_block(*br, scope);
                }
                if let Some(eb) = &pif.else_branch {
                    self.walk_block(*eb, scope);
                }
            }
            StatementKind::PreprocDefine { .. } | StatementKind::PreprocUndefine { .. } => {}
            StatementKind::PreprocMessage { expression } => {
                self.walk_expression(*expression, scope, AccessMode::Read);
            }

            // ---- Assignment forms ----------------------------------------
            StatementKind::Assignment { target, value } => {
                self.walk_expression(*target, scope, AccessMode::Write);
                self.walk_expression(*value, scope, AccessMode::Read);
            }
            StatementKind::Assign { assignments } => {
                for pair in self.ctx.pools.assigns(*assignments) {
                    self.walk_expression(pair.target, scope, AccessMode::Write);
                    self.walk_expression(pair.value, scope, AccessMode::Read);
                }
            }
            StatementKind::ExpressionStatement(expr) => {
                self.walk_expression(*expr, scope, AccessMode::Read);
            }
            StatementKind::Return(opt) => {
                if let Some(e) = *opt {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            StatementKind::Throw(expr) => {
                self.walk_expression(*expr, scope, AccessMode::Read);
            }

            // ---- Output / display ----------------------------------------
            StatementKind::Display {
                stream_name,
                items,
                except,
                frame,
                widget_options,
            } => {
                if let Some(s) = stream_name {
                    self.resolve_statement_ident(
                        s,
                        scope,
                        &[NamespaceId::Streams],
                        AccessMode::Read,
                    );
                }
                for item in items {
                    self.walk_display_value(item.expression, scope);
                    if let Some(w) = item.when_condition {
                        self.walk_expression(w, scope, AccessMode::Read);
                    }
                }
                for &option in self.ctx.pools.exprs(*widget_options) {
                    self.walk_expression(option, scope, AccessMode::Read);
                }
                self.walk_except_fields(items, self.ctx.pools.exprs(*except), scope);
                if let Some(fr) = frame {
                    self.resolve_statement_ident(
                        fr,
                        scope,
                        &[NamespaceId::Frames],
                        AccessMode::Read,
                    );
                }
            }
            StatementKind::Put { stream_name, items } => {
                if let Some(s) = stream_name {
                    self.resolve_statement_ident(
                        s,
                        scope,
                        &[NamespaceId::Streams],
                        AccessMode::Read,
                    );
                }
                for &e in self.ctx.pools.exprs(*items) {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            StatementKind::Export {
                stream_name,
                delimiter,
                items,
            }
            | StatementKind::Import {
                stream_name,
                delimiter,
                targets: items,
            } => {
                if let Some(s) = stream_name {
                    self.resolve_statement_ident(
                        s,
                        scope,
                        &[NamespaceId::Streams],
                        AccessMode::Read,
                    );
                }
                if let Some(d) = *delimiter {
                    self.walk_expression(d, scope, AccessMode::Read);
                }
                let mode = if matches!(stmt.kind, StatementKind::Import { .. }) {
                    AccessMode::Write
                } else {
                    AccessMode::Read
                };
                for &e in self.ctx.pools.exprs(*items) {
                    self.walk_expression(e, scope, mode);
                }
                // One name alone may be a record: `IMPORT customer.`
                if let [only] = self.ctx.pools.exprs(*items)
                    && let item = self.ctx.pools.expr(*only)
                    && matches!(item.kind, ExpressionKind::Identifier(_))
                {
                    self.soften_record_miss_without_schema(item.id);
                }
            }
            StatementKind::Form { items, fields } => {
                for &e in self.ctx.pools.exprs(*items) {
                    if !self.walk_frame_item(e, scope) {
                        self.walk_expression(e, scope, AccessMode::Read);
                    }
                }
                self.note_statement_fields(stmt.span, scope);
                self.note_frame_field_sources(fields, scope);
            }
            StatementKind::Enable { items }
            | StatementKind::WaitFor { widgets: items }
            | StatementKind::Disable { items } => {
                for &e in self.ctx.pools.exprs(*items) {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            StatementKind::Hide { stream_name, items }
            | StatementKind::View { stream_name, items } => {
                if let Some(s) = stream_name {
                    self.resolve_statement_ident(
                        s,
                        scope,
                        &[NamespaceId::Streams],
                        AccessMode::Read,
                    );
                }
                for &e in self.ctx.pools.exprs(*items) {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            StatementKind::Update {
                targets,
                options,
                fields,
            } => {
                for &e in self.ctx.pools.exprs(*targets) {
                    self.walk_expression(e, scope, AccessMode::ReadWrite);
                }
                for &e in self.ctx.pools.exprs(*options) {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
                self.note_frame_field_sources(fields, scope);
            }
            StatementKind::Set {
                targets,
                options,
                fields,
            } => {
                for &e in self.ctx.pools.exprs(*targets) {
                    self.walk_expression(e, scope, AccessMode::Write);
                }
                for &e in self.ctx.pools.exprs(*options) {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
                self.note_frame_field_sources(fields, scope);
            }
            StatementKind::PromptFor {
                stream_name,
                targets,
                options,
                fields,
            } => {
                if let Some(s) = stream_name {
                    self.resolve_statement_ident(
                        s,
                        scope,
                        &[NamespaceId::Streams],
                        AccessMode::Read,
                    );
                }
                for &e in self
                    .ctx
                    .pools
                    .exprs(*targets)
                    .iter()
                    .chain(self.ctx.pools.exprs(*options))
                {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
                self.note_frame_field_sources(fields, scope);
            }
            StatementKind::Pause {
                duration: a,
                message: b,
            } => {
                for e in (*a).into_iter().chain(*b) {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            StatementKind::Down { stream_name, lines }
            | StatementKind::Up { stream_name, lines } => {
                if let Some(s) = stream_name {
                    self.resolve_statement_ident(
                        s,
                        scope,
                        &[NamespaceId::Streams],
                        AccessMode::Read,
                    );
                }
                if let Some(e) = *lines {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            StatementKind::Message {
                items,
                set_targets,
                fields,
            } => {
                for &e in self.ctx.pools.exprs(*items) {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
                for t in set_targets {
                    self.resolve_statement_ident(
                        t,
                        scope,
                        &[NamespaceId::Values],
                        AccessMode::Write,
                    );
                }
                self.note_frame_field_sources(fields, scope);
            }

            // ---- RUN / buffer ops ---------------------------------------
            StatementKind::Run {
                target,
                arguments,
                in_handle,
                persistent_handle,
                async_handle,
                event_procedure,
                ..
            } => {
                match target {
                    RunTarget::Literal {
                        id,
                        name,
                        name_span,
                    } => self.resolve_run_target(
                        *id,
                        self.ctx.pools.name(*name),
                        *name_span,
                        scope,
                        in_handle.is_some(),
                    ),
                    RunTarget::Dynamic(e) => {
                        // The expression is walked first and its resolution is
                        // left strictly alone: `RUN VALUE(c-name)` reads
                        // `c-name` exactly as it always has, and the unknowable
                        // fact is about the *target*, which is a different thing
                        // recorded at a different node.
                        self.walk_expression(*e, scope, AccessMode::Read);
                        self.record_computed_run_target(stmt.id, stmt.span, in_handle.is_some());
                    }
                }
                for arg in self.ctx.pools.run_args(*arguments) {
                    let mode = direction_access(arg.direction);
                    let arg_expr = self.ctx.pools.expr(arg.expression);
                    let is_buffer = matches!(arg_expr.kind, ExpressionKind::Identifier(_))
                        || self.is_buffer_phrase(arg.expression);
                    let operand = if is_buffer {
                        Operand::BufferArgument
                    } else {
                        Operand::FieldArgument
                    };
                    self.at_operand(operand, |walker| {
                        walker.walk_expression(arg.expression, scope, mode);
                    });
                    // A write-back argument means the callee assigns into the
                    // caller's variable — a genuine use of the binding even
                    // when the call site never reads it back. Reuse the
                    // resolution `walk_expression` just recorded rather than
                    // resolving again; non-identifier and unresolved arguments
                    // simply miss and are a no-op.
                    if mode != AccessMode::Read
                        && matches!(arg_expr.kind, ExpressionKind::Identifier(_))
                        && let Some(Resolution::Resolved(sym)) = self.references.get(arg_expr.id)
                    {
                        let sym = *sym;
                        self.output_args.insert(sym);
                    }
                }
                if let Some(h) = *in_handle {
                    self.walk_expression(h, scope, AccessMode::Read);
                }
                if let Some(h) = *persistent_handle {
                    self.walk_expression(h, scope, AccessMode::Write);
                }
                if let Some(h) = *async_handle {
                    self.walk_expression(h, scope, AccessMode::Write);
                }
                if let Some(e) = *event_procedure {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            // The operand is an expression, so it resolves like any other and the
            // handle it names is credited a read. That is the whole point of
            // head-parsing the form: skipping it harvested every identifier it
            // passed over and marked them touched-by-something-unmodelled, which
            // silenced the count-gated rules for the rest of the file.
            StatementKind::DeleteObject {
                target,
                extra_targets,
                ..
            } => {
                self.walk_expression(*target, scope, AccessMode::Read);
                for &t in self.ctx.pools.exprs(*extra_targets) {
                    self.walk_expression(t, scope, AccessMode::Read);
                }
            }
            StatementKind::CreateWidgetPool { name, .. }
            | StatementKind::DeleteWidgetPool { name, .. } => {
                if let Some(n) = *name {
                    self.walk_expression(n, scope, AccessMode::Read);
                }
            }
            StatementKind::ReleaseObject { target, .. } => {
                self.walk_expression(*target, scope, AccessMode::Read);
            }
            StatementKind::Apply { event, target } => {
                for e in (*event).into_iter().chain(*target) {
                    self.walk_lenient_operand(e, scope);
                }
            }
            StatementKind::Clear { frame } => {
                if let Some(f) = frame {
                    self.resolve_statement_ident(
                        f,
                        scope,
                        &[NamespaceId::Frames],
                        AccessMode::Read,
                    );
                }
            }
            StatementKind::Accumulate { expression, breaks } => {
                for e in std::iter::once(*expression)
                    .chain(self.ctx.pools.exprs(*breaks).iter().copied())
                {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            StatementKind::Operands {
                stream_name,
                reads,
                write,
            } => {
                if let Some(s) = stream_name {
                    self.resolve_statement_ident(
                        s,
                        scope,
                        &[NamespaceId::Streams],
                        AccessMode::Read,
                    );
                }
                for &e in self.ctx.pools.exprs(*reads) {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
                // Only on Linux is a missing key known to replace the old value.
                if let Some(target) = *write {
                    self.walk_expression(target, scope, AccessMode::ReadWrite);
                }
            }
            StatementKind::Color { stream_name, items } => {
                if let Some(s) = stream_name {
                    self.resolve_statement_ident(
                        s,
                        scope,
                        &[NamespaceId::Streams],
                        AccessMode::Read,
                    );
                }
                for &e in self.ctx.pools.exprs(*items) {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            StatementKind::CopyLob {
                source,
                target,
                target_file,
                options,
                ..
            } => {
                self.walk_expression(*source, scope, AccessMode::Read);
                // An `APPEND` or `OVERLAY` target is read too.
                let mode = if *target_file {
                    AccessMode::Read
                } else {
                    AccessMode::ReadWrite
                };
                self.walk_expression(*target, scope, mode);
                for &e in self.ctx.pools.exprs(*options) {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            StatementKind::OpenQuery {
                query,
                records,
                by,
                max_rows,
            } => {
                // With two or more databases the table operands of the text
                // alone say what each name binds.
                self.in_place(Place::Unread, |walker| {
                    // A query name is not a declared symbol, as for `GET`.
                    let namespaces = [NamespaceId::Values];
                    walker.resolve_statement_ident(query, scope, &namespaces, AccessMode::Read);
                    walker.walk_query(*records, *by, *max_rows, scope);
                });
            }
            // A bare query name is not a declared symbol.
            StatementKind::Get { query, .. } => self.walk_lenient_operand(*query, scope),
            StatementKind::Reposition {
                query, operands, ..
            } => {
                self.walk_lenient_operand(*query, scope);
                for &e in self.ctx.pools.exprs(*operands) {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
                self.note_statement_fields(stmt.span, scope);
            }
            StatementKind::Close {
                target,
                status,
                handle,
                ..
            } => {
                self.walk_lenient_operand(*target, scope);
                if let Some(e) = *status {
                    self.walk_expression(e, scope, AccessMode::Write);
                }
                if let Some(e) = *handle {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
            }
            StatementKind::Delete { buffer, .. } => {
                self.resolve_record_ident_as(
                    buffer,
                    scope,
                    &[NamespaceId::Buffers, NamespaceId::Tables],
                    AccessMode::Read,
                    AccessMode::Write,
                );
            }
            StatementKind::Release { buffer, .. } | StatementKind::Validate { buffer, .. } => {
                self.resolve_record_ident(
                    buffer,
                    scope,
                    &[NamespaceId::Buffers, NamespaceId::Tables],
                    AccessMode::Read,
                );
            }
            StatementKind::BufferCopy {
                source,
                target,
                assignments,
                ..
            } => {
                self.at_operand(Operand::Source, |walker| {
                    let namespaces = [NamespaceId::Buffers];
                    walker.resolve_record_ident(source, scope, &namespaces, AccessMode::Read);
                });
                self.at_operand(Operand::Target, |walker| {
                    let namespaces = [NamespaceId::Buffers];
                    walker.resolve_record_ident(target, scope, &namespaces, AccessMode::Write);
                });
                for pair in self.ctx.pools.assigns(*assignments) {
                    self.walk_expression(pair.target, scope, AccessMode::Write);
                    self.walk_expression(pair.value, scope, AccessMode::Read);
                }
            }
            StatementKind::BufferCompare {
                source,
                target,
                result_var,
                ..
            } => {
                for (record, operand) in [(source, Operand::Source), (target, Operand::Target)] {
                    self.at_operand(operand, |walker| {
                        let namespaces = [NamespaceId::Buffers];
                        walker.resolve_record_ident(record, scope, &namespaces, AccessMode::Read);
                    });
                }
                if let Some(rv) = result_var {
                    self.resolve_statement_ident(
                        rv,
                        scope,
                        &[NamespaceId::Values],
                        AccessMode::Write,
                    );
                }
            }
            StatementKind::Create { target, .. } => match target {
                CreateTarget::Name(n) => {
                    self.resolve_record_ident(
                        n,
                        scope,
                        &[NamespaceId::Buffers, NamespaceId::Tables],
                        AccessMode::Write,
                    );
                }
                CreateTarget::Handle(create) => {
                    let CreateHandle {
                        handle,
                        widget_pool,
                        class,
                        assignments,
                        triggers,
                        connect,
                        for_table,
                        ..
                    } = &**create;
                    // Under a FRAME or PARENT the widget tree owns the widget, so
                    // the handle needs no later read.
                    let owned = assignments.iter().any(|a| {
                        let attr = self.ctx.pools.ident(a.attribute);
                        attr.eq_ignore_ascii_case("FRAME") || attr.eq_ignore_ascii_case("PARENT")
                    });
                    let mode = if owned {
                        AccessMode::ReadWrite
                    } else {
                        AccessMode::Write
                    };
                    self.walk_expression(*handle, scope, mode);
                    if let Some(t) = *for_table {
                        self.walk_lenient_operand(t, scope);
                        self.note_runtime_table(t);
                    }
                    for e in [*widget_pool, *class].into_iter().flatten() {
                        self.walk_expression(e, scope, AccessMode::Read);
                    }
                    if let Some(file) = connect.as_ref().and_then(|c| c.file) {
                        self.walk_expression(file, scope, AccessMode::Read);
                    }
                    for a in assignments {
                        self.walk_expression(a.value, scope, AccessMode::Read);
                    }
                    if !triggers.is_empty() {
                        let ts = self
                            .find_child_scope(scope, stmt.id, ScopeKind::Trigger)
                            .unwrap_or(scope);
                        for trigger in triggers {
                            match &trigger.action {
                                OnAction::Block(body) => {
                                    let span = self.ctx.pools.stmt(*body).span;
                                    self.in_unit(UnitKind::WidgetTrigger, span, |walker| {
                                        walker.walk_statement(walker.ctx.pools.stmt(*body), ts);
                                    });
                                }
                                OnAction::PersistentRun {
                                    procedure,
                                    in_handle,
                                    arguments,
                                } => {
                                    if let PersistentRunTarget::Name(target) = procedure {
                                        self.resolve_run_target(
                                            trigger.id,
                                            self.ctx.pools.name(target.name),
                                            target.span,
                                            scope,
                                            in_handle.is_some(),
                                        );
                                    }
                                    for arg in procedure
                                        .expression()
                                        .into_iter()
                                        .chain(*in_handle)
                                        .chain(self.ctx.pools.exprs(*arguments).iter().copied())
                                    {
                                        self.walk_expression(arg, scope, AccessMode::Read);
                                    }
                                }
                                OnAction::Revert => {}
                            }
                        }
                    }
                }
            },

            // ---- Event pub/sub ------------------------------------------
            StatementKind::Publish {
                event_name,
                from_handle,
                arguments,
            } => {
                self.walk_expression(*event_name, scope, AccessMode::Read);
                if let Some(fh) = *from_handle {
                    self.walk_expression(fh, scope, AccessMode::Read);
                }
                for arg in self.ctx.pools.run_args(*arguments) {
                    self.walk_expression(arg.expression, scope, AccessMode::Read);
                }
            }
            StatementKind::Subscribe {
                subscriber,
                event_name,
                target,
                ..
            } => {
                if let Some(s) = *subscriber {
                    self.walk_expression(s, scope, AccessMode::Read);
                }
                self.walk_expression(*event_name, scope, AccessMode::Read);
                if let SubscribeTarget::InHandle(h) = target {
                    self.walk_expression(*h, scope, AccessMode::Read);
                }
            }
            StatementKind::Unsubscribe {
                subscriber,
                event_name,
                in_handle,
            } => {
                if let Some(s) = *subscriber {
                    self.walk_expression(s, scope, AccessMode::Read);
                }
                if let Some(e) = *event_name {
                    self.walk_expression(e, scope, AccessMode::Read);
                }
                if let Some(h) = *in_handle {
                    self.walk_expression(h, scope, AccessMode::Read);
                }
            }

            // ---- Stream I/O ---------------------------------------------
            StatementKind::StreamIo {
                stream_name,
                operation,
                ..
            } => {
                if let Some(s) = stream_name {
                    self.resolve_statement_ident(
                        s,
                        scope,
                        &[NamespaceId::Streams],
                        AccessMode::Read,
                    );
                }
                match operation {
                    StreamOperation::From(target)
                    | StreamOperation::To { target, .. }
                    | StreamOperation::Through(target) => {
                        // `PRINTER` is the device: the word names nothing
                        // that a source declares.
                        if let Some(e) = target.expression()
                            && !matches!(
                                &self.ctx.pools.expr(e).kind,
                                ExpressionKind::Identifier(i)
                                    if self.ctx.pools.name(i.name).eq_ignore_ascii_case("PRINTER")
                            )
                        {
                            self.walk_expression(e, scope, AccessMode::Read);
                        }
                    }
                    StreamOperation::Close => {}
                }
            }

            // ---- External / leaf forms ----------------------------------
            StatementKind::Using {
                id,
                type_name,
                name_span,
                source,
            } => self.resolve_using(*id, type_name, *name_span, *source),
            StatementKind::Leave(_) | StatementKind::Next(_) => {}
            StatementKind::IncludeReference { .. } | StatementKind::IncludeArgReference { .. } => {}
            // Annotation names and attributes are metadata: nothing to resolve.
            StatementKind::Empty | StatementKind::Annotation(_) => {}
            StatementKind::Skipped {
                names,
                may_reference_tables,
                ..
            } => {
                self.credit_unmodelled_names(names, scope);
                if *may_reference_tables {
                    self.credit_unmodelled_table_names(names, scope);
                }
                if self.note_skipped_records(stmt.span, scope) {
                    self.note_unmodelled_schema_buffers(names, scope);
                } else {
                    self.note_unmodelled_schema_tables(names, scope);
                }
                self.note_unmodelled_span(stmt.span);
                self.note_unmodelled_class_runs(stmt.span, scope);
            }
        }
    }

    // ------------------------------------------------------------------
    // Expression walking
    // ------------------------------------------------------------------

    /// Walk one argument of a call: a stated mode gives its access, else `unstated` does.
    /// `true` when the argument states no mode and the callee could write it.
    fn walk_argument(&mut self, argument: ExprId, scope: ScopeId, unstated: AccessMode) -> bool {
        let Some(direction) = self.ctx.pools.argument_mode(argument) else {
            self.walk_expression(argument, scope, unstated);
            return written_node(self.ctx.pools, argument).is_some();
        };
        let mode = direction_access(direction);
        self.walk_expression(argument, scope, mode);
        if mode != AccessMode::Read
            && let Some(node) = written_node(self.ctx.pools, argument)
            && let Some(Resolution::Resolved(sym)) = self.references.get(node)
        {
            let sym = *sym;
            self.output_args.insert(sym);
        }
        false
    }

    fn leave_call_open(&mut self, call: OpenCall) {
        if may_write_back(
            self.ctx.pools,
            self.symbols,
            &self.references,
            &self.types,
            &call,
        ) {
            self.symbols.push_open_call(call);
        }
    }

    /// Resolve the handler of a subscription when it names a method: a bare
    /// name in a class, or `subscriber:name`. A value of the name comes first.
    /// `false` leaves every other argument, such as the character expression
    /// that names an internal procedure, to the ordinary walk.
    fn walk_event_handler(&mut self, expr_id: ExprId, scope: ScopeId) -> bool {
        let expr = self.ctx.pools.expr(expr_id);
        let namespaces = &[
            NamespaceId::Values,
            NamespaceId::Buffers,
            NamespaceId::Functions,
        ];
        match &expr.kind {
            ExpressionKind::Identifier(id) if self.current_class.is_some() => {
                self.note_site_as(
                    name_span(expr),
                    SiteTarget::Reference(expr.id),
                    AccessMode::Read,
                );
                self.resolve_expr_ident(id, expr.id, scope, namespaces, AccessMode::Read);
                self.note_method_call(expr.id, id);
                true
            }
            ExpressionKind::MemberAccess { object, member } => {
                self.walk_receiver(*object, scope);
                self.note_site_as(
                    member.span,
                    SiteTarget::Reference(expr.id),
                    AccessMode::Read,
                );
                self.resolve_member_reference(
                    *object,
                    member,
                    expr.id,
                    namespaces,
                    AccessMode::Read,
                );
                true
            }
            _ => false,
        }
    }

    /// One value of `DISPLAY`. `v (TOTAL)` parses as a call of `v`; when `v` is
    /// no function but a value in scope, the parentheses hold the aggregate
    /// phrase, whose word names nothing.
    fn walk_display_value(&mut self, item: ExprId, scope: ScopeId) {
        let expr = self.ctx.pools.expr(item);
        if let ExpressionKind::FunctionCall { name, arguments } = &expr.kind
            && let [argument] = self.ctx.pools.exprs(*arguments)
            && let ExpressionKind::Identifier(word) = &self.ctx.pools.expr(*argument).kind
            && is_aggregate_word(self.ctx.pools.name(word.name))
            && !is_builtin_function(self.ctx.pools.ident(*name))
            && self
                .lookup_statement_ident(
                    name,
                    scope,
                    &[NamespaceId::Functions, NamespaceId::Procedures],
                )
                .is_none()
            && self
                .lookup_statement_ident(name, scope, &[NamespaceId::Values])
                .is_some()
        {
            self.note_site(name.span, SiteTarget::Reference(expr.id));
            self.resolve_expr_ident(
                name,
                expr.id,
                scope,
                &[NamespaceId::Values],
                AccessMode::Read,
            );
        } else {
            self.walk_expression(item, scope, AccessMode::Read);
        }
    }

    fn walk_expression(&mut self, expr_id: ExprId, scope: ScopeId, mode: AccessMode) {
        if self.ctx.schema.is_multi() && self.walk_buffer_phrase(expr_id, scope, mode) {
            return;
        }
        let expr = self.ctx.pools.expr(expr_id);
        self.note_site_as(name_span(expr), SiteTarget::Reference(expr.id), mode);
        match &expr.kind {
            ExpressionKind::Literal(_) => {}

            ExpressionKind::Identifier(id) => {
                // Bare identifier — try Values, then Buffers (ABL's default
                // buffer / implicit-buffer fallthrough).
                self.resolve_expr_ident(
                    id,
                    expr.id,
                    scope,
                    &[NamespaceId::Values, NamespaceId::Buffers],
                    mode,
                );
                // `BUFFER t` names a record, wherever it stands.
                if matches!(
                    self.references.get(expr.id),
                    Some(Resolution::Unresolved { .. })
                ) && self.is_buffer_phrase(expr_id)
                {
                    self.soften_record_miss_without_schema(expr.id);
                }
                // `THIS-OBJECT` in a class body is a value of that class.
                if self
                    .ctx
                    .pools
                    .ident(*id)
                    .eq_ignore_ascii_case("this-object")
                    && let Some(class) = self.current_class
                    && let Some(Resolution::Resolved(sym)) = self.references.get(expr.id)
                    && self.symbols.get(*sym).kind == SymbolKind::BuiltIn
                {
                    self.symbols.record_expr_class(expr.id, class);
                }
            }

            ExpressionKind::Add(l, r)
            | ExpressionKind::Minus(l, r)
            | ExpressionKind::Multiply(l, r)
            | ExpressionKind::Divide(l, r)
            | ExpressionKind::Modulo(l, r)
            | ExpressionKind::Equal(l, r)
            | ExpressionKind::NotEqual(l, r)
            | ExpressionKind::LessThan(l, r)
            | ExpressionKind::LessThanOrEqual(l, r)
            | ExpressionKind::GreaterThan(l, r)
            | ExpressionKind::GreaterThanOrEqual(l, r)
            | ExpressionKind::And(l, r)
            | ExpressionKind::Or(l, r)
            | ExpressionKind::Begins(l, r)
            | ExpressionKind::Matches(l, r)
            | ExpressionKind::Contains(l, r) => {
                self.walk_expression(*l, scope, AccessMode::Read);
                self.walk_expression(*r, scope, AccessMode::Read);
            }
            ExpressionKind::Negate(e) | ExpressionKind::Not(e) => {
                self.walk_expression(*e, scope, AccessMode::Read);
            }
            ExpressionKind::IfThenElse(c, t, e) => {
                self.walk_expression(*c, scope, AccessMode::Read);
                self.walk_expression(*t, scope, AccessMode::Read);
                self.walk_expression(*e, scope, AccessMode::Read);
            }

            ExpressionKind::FunctionCall { name, arguments } => {
                self.note_site(name.span, SiteTarget::Reference(expr.id));
                let callee = self.ctx.pools.ident(*name);
                let args = self.ctx.pools.exprs(*arguments);
                // Functions and Procedures share a call surface in expression
                // position (internal procedure calls surface as function
                // calls syntactically).
                //
                // In an item list (`PUT x (y)`, `MESSAGE x (y)`) a variable
                // followed by a parenthesised expression parses as a call. When
                // the name is no function but a value in scope, it is that value
                // and the parenthesised expression is the next item.
                let namespaces: &[NamespaceId] = if !is_builtin_function(callee)
                    && self
                        .lookup_statement_ident(
                            name,
                            scope,
                            &[NamespaceId::Functions, NamespaceId::Procedures],
                        )
                        .is_none()
                    && self
                        .lookup_statement_ident(name, scope, &[NamespaceId::Values])
                        .is_some()
                {
                    &[NamespaceId::Values]
                } else {
                    &[NamespaceId::Functions, NamespaceId::Procedures]
                };
                self.resolve_expr_ident(name, expr.id, scope, namespaces, AccessMode::Read);
                // The operand of `PAGE-NUMBER(s)` and its siblings is a stream
                // name, not a value. It resolves in the stream namespace, and an
                // unknown stream (declared in an unseen include) stays unjudged.
                if is_stream_operand_function(callee)
                    && let [arg_id] = args
                    && let arg = self.ctx.pools.expr(*arg_id)
                    && let ExpressionKind::Identifier(stream) = &arg.kind
                {
                    if self
                        .lookup_statement_ident(stream, scope, &[NamespaceId::Streams])
                        .is_some()
                    {
                        self.note_site(stream.span, SiteTarget::Reference(arg.id));
                        self.resolve_expr_ident(
                            stream,
                            arg.id,
                            scope,
                            &[NamespaceId::Streams],
                            AccessMode::Read,
                        );
                    }
                    return;
                }
                let sequence = crate::sequence_operand(name, *arguments, self.ctx.pools);
                match &sequence {
                    Some(op) => self.resolve_sequence_operand(op),
                    // A dynamic function with no literal operand: the name is
                    // computed, so any sequence can be read.
                    None if is_dynamic_sequence_function(callee) => {
                        self.symbols.record_computed_sequence_call();
                    }
                    None => {}
                }
                // A user function never takes a type operand, so the built-in
                // reading applies only when the callee did not resolve here.
                let type_name =
                    if matches!(self.references.get(expr.id), Some(Resolution::Resolved(_))) {
                        None
                    } else {
                        type_operand(name, *arguments, self.ctx.pools)
                            .map(|(operand, raw)| (operand.id, raw))
                    };
                // The operand of `AVAILABLE` and its siblings is a record.
                let record_operand = record_function_operand(callee).filter(|_| {
                    args.len() == 1
                        && !matches!(self.references.get(expr.id), Some(Resolution::Resolved(_)))
                });
                let takes_record = record_operand.is_some();
                let mut open = false;
                // The arguments of `NEXT-VALUE` / `CURRENT-VALUE` are a sequence
                // name and a logical database name, neither a symbol.
                if !sequence.is_some_and(|op| op.is_static) {
                    // `SET-SIZE(m) = 16` and its siblings assign through a
                    // function call: the target operand takes the access the
                    // assignment makes, not a read.
                    let target = (mode != AccessMode::Read)
                        .then(|| pseudo_function_target(callee))
                        .flatten();
                    for (i, &a_id) in args.iter().enumerate() {
                        let a = self.ctx.pools.expr(a_id);
                        match &type_name {
                            Some((id, raw)) if *id == a.id => {
                                self.resolve_type_operand(a, raw, scope);
                            }
                            _ if let Some(operand) = record_operand => {
                                self.at_operand(operand, |walker| {
                                    if !walker.resolve_db_qualified_record(a, scope) {
                                        walker.walk_expression(a_id, scope, AccessMode::Read);
                                    }
                                });
                            }
                            _ => {
                                let arg_mode = match target {
                                    Some((index, access)) if index == i => access,
                                    _ => AccessMode::Read,
                                };
                                open |= self.walk_argument(a_id, scope, arg_mode);
                            }
                        }
                    }
                }
                // `CAST(x, Cls)` is a value of `Cls`.
                if callee.eq_ignore_ascii_case("cast")
                    && let Some((operand, _)) = &type_name
                    && let Some(Resolution::Resolved(class)) = self.references.get(*operand)
                    && matches!(
                        self.symbols.get(*class).kind,
                        SymbolKind::Class | SymbolKind::Interface
                    )
                {
                    self.symbols.record_expr_class(expr.id, *class);
                }
                self.note_method_call(expr.id, name);
                // A built-in function, `DYNAMIC-FUNCTION` and its siblings write back no
                // argument that states no mode.
                let builtin = matches!(
                    self.references.get(expr.id),
                    Some(Resolution::Unresolved { name, .. }) if is_builtin_function(name)
                );
                if open && !builtin {
                    self.leave_call_open(OpenCall {
                        call: expr.id,
                        receiver: None,
                        arguments: *arguments,
                    });
                }
                if takes_record
                    && let [arg_id] = args
                    && let arg = self.ctx.pools.expr(*arg_id)
                    && matches!(arg.kind, ExpressionKind::Identifier(_))
                {
                    self.soften_record_miss_without_schema(arg.id);
                }
            }
            ExpressionKind::MethodCall {
                object,
                method,
                arguments,
            } => {
                // The receiver may be a local handle, a package-qualified type
                // (`acme.security.Auth:Check`), or a static class name
                // (`AppState:CurrentUser`). Unresolved receivers are
                // softened to External so LINT0001 does not fire on type
                // references the single-file model cannot see (#58 D/C).
                if is_event_method(self.ctx.pools.ident(*method)) {
                    self.walk_event_receiver(*object, scope);
                } else {
                    self.walk_receiver(*object, scope);
                }
                self.note_site(method.span, SiteTarget::Reference(expr.id));
                // A method is a cross-class member: with no index it stays
                // unrecorded, as it always has been; with one, it resolves
                // against the receiver's class. `Functions` only, so `obj:foo()`
                // cannot land on a property named `foo`.
                self.resolve_member_reference(
                    *object,
                    method,
                    expr.id,
                    &[NamespaceId::Functions],
                    AccessMode::Read,
                );
                // The one argument of a class event's `Subscribe` or
                // `Unsubscribe` is the name of a handler method. A method of a
                // class that has one of these names takes a value.
                let subscription = self.ctx.pools.exprs(*arguments).len() == 1
                    && is_event_subscription(self.ctx.pools.ident(*method))
                    && !matches!(self.references.get(expr.id), Some(Resolution::Resolved(_)));
                let mut open = false;
                for &a in self.ctx.pools.exprs(*arguments) {
                    if subscription && self.walk_event_handler(a, scope) {
                        continue;
                    }
                    open |= self.walk_argument(a, scope, AccessMode::Read);
                }
                if open {
                    self.leave_call_open(OpenCall {
                        call: expr.id,
                        receiver: Some(*object),
                        arguments: *arguments,
                    });
                }
            }
            ExpressionKind::MemberAccess { object, member } => {
                self.walk_receiver(*object, scope);
                self.note_site_as(member.span, SiteTarget::Reference(expr.id), mode);
                // `Values` only, mirroring where the declare pass binds a
                // locally declared property: `obj:foo` cannot land on a method.
                // The access mode is the enclosing one, so `obj:prop = 1` credits
                // a write.
                self.resolve_member_reference(
                    *object,
                    member,
                    expr.id,
                    &[NamespaceId::Values],
                    mode,
                );
            }
            ExpressionKind::ArrayAccess { array, index } => {
                self.walk_expression(*array, scope, mode);
                self.walk_expression(*index, scope, AccessMode::Read);
            }

            ExpressionKind::FieldAccess { qualifier, field } => {
                self.resolve_field_access(*qualifier, field, expr.id, scope, mode);
            }

            ExpressionKind::New {
                class_name,
                type_arguments,
                arguments,
            } => {
                let class_name = self.ctx.pools.name(*class_name);
                let atom = fold_atom(class_name);
                let span = VirtualSpan::new(expr.span.start, expr.span.end);
                if let Some(type_arguments) = type_arguments {
                    let type_arguments = self.ctx.pools.type_args(*type_arguments);
                    self.note_type_arguments(type_arguments, scope, TypeSearch::Exact);
                }
                // A `NEW` operand is unambiguously a type name, so unlike a
                // receiver it gets the full workspace search and a miss is a
                // fact about the workspace rather than a shrug.
                let lookup = self.resolve_type_name(class_name, scope, span);
                self.note_class_site(class_name, lookup, span);
                if self.ctx.record_sites {
                    // The class name after `NEW`, apart from the whole expression.
                    let keyword = VirtualSpan::new(expr.span.start, expr.span.start + 3);
                    if let Some(name) = self.type_name_after(class_name, keyword) {
                        self.note_type_site(class_name, lookup, name);
                    }
                }
                match lookup {
                    TypeLookup::Local(sym) | TypeLookup::Indexed(sym) => {
                        self.references.insert(expr.id, Resolution::Resolved(sym));
                        self.bump_count(sym, AccessMode::Read);
                    }
                    // No rule judges how often a built-in type is used.
                    TypeLookup::BuiltinSure(sym) => {
                        self.references.insert(expr.id, Resolution::Resolved(sym));
                    }
                    TypeLookup::NotFound => {
                        let name_span = self
                            .find_type_span(
                                class_name,
                                expr.span.start.saturating_add(3),
                                expr.span.end,
                            )
                            .unwrap_or(expr.span);
                        self.references.insert(
                            expr.id,
                            Resolution::Unresolved {
                                reason: self.absent_type_reason_at(class_name, &atom, name_span),
                                name: atom,
                            },
                        );
                    }
                    TypeLookup::Unusable => {
                        self.references.insert(
                            expr.id,
                            Resolution::Unresolved {
                                name: atom,
                                reason: UnresolvedReason::PresentButUnusable,
                            },
                        );
                    }
                    TypeLookup::Unknowable => {
                        self.references.insert(
                            expr.id,
                            Resolution::Unresolved {
                                name: atom,
                                reason: UnresolvedReason::Unknowable,
                            },
                        );
                    }
                    // No index attached: today's answer, unchanged. `NEW` of a
                    // `USING`-imported class is the archetypal `External`.
                    TypeLookup::NotLooked => {
                        self.references.insert(
                            expr.id,
                            Resolution::Unresolved {
                                name: atom,
                                reason: UnresolvedReason::External,
                            },
                        );
                    }
                    TypeLookup::Builtin(_) | TypeLookup::External => {
                        self.references.insert(
                            expr.id,
                            Resolution::Unresolved {
                                name: atom,
                                reason: UnresolvedReason::External,
                            },
                        );
                    }
                    // A .NET class of the catalog: still `External` to every
                    // rule, and a value of the class for member access.
                    TypeLookup::Dotnet(type_id) => {
                        self.symbols.dotnet_facts_mut().record_expr(
                            expr.id,
                            DotnetExpr {
                                type_id,
                                role: DotnetRole::Instance,
                            },
                        );
                        self.references.insert(
                            expr.id,
                            Resolution::Unresolved {
                                name: atom,
                                reason: UnresolvedReason::External,
                            },
                        );
                    }
                }
                let mut open = false;
                for &a in self.ctx.pools.exprs(*arguments) {
                    open |= self.walk_argument(a, scope, AccessMode::Read);
                }
                if open {
                    self.leave_call_open(OpenCall {
                        call: expr.id,
                        receiver: None,
                        arguments: *arguments,
                    });
                }
            }

            ExpressionKind::CanFind {
                buffer,
                where_clause,
                ..
            } => {
                self.at_operand(Operand::CanFind, |walker| {
                    let namespaces = [NamespaceId::Buffers, NamespaceId::Tables];
                    walker.resolve_expr_ident(
                        buffer,
                        expr.id,
                        scope,
                        &namespaces,
                        AccessMode::Read,
                    );
                });
                self.soften_record_miss_without_schema(expr.id);
                self.with_can_find_record(buffer, scope, |walker| {
                    if let Some(w) = *where_clause {
                        walker.with_unread_records([buffer], scope, |walker| {
                            walker.walk_expression(w, scope, AccessMode::Read);
                        });
                    }
                    let end =
                        where_clause.map_or(expr.span.end, |w| walker.ctx.pools.expr(w).span.start);
                    walker.note_unmodelled_text(
                        Span {
                            start: buffer.span.end,
                            end,
                        },
                        scope,
                    );
                });
            }

            ExpressionKind::IncludeReference { .. }
            | ExpressionKind::IncludeArgReference { .. }
            | ExpressionKind::PreprocReference(_) => {}
            ExpressionKind::PreprocIf(id) => {
                let pif = self.ctx.pools.preproc_if(*id);
                self.walk_expression(pif.condition, scope, AccessMode::Read);
                self.walk_expression(pif.then_branch, scope, mode);
                for (c, br) in &pif.elseif_branches {
                    self.walk_expression(*c, scope, AccessMode::Read);
                    self.walk_expression(*br, scope, mode);
                }
                if let Some(eb) = pif.else_branch {
                    self.walk_expression(eb, scope, mode);
                }
            }
        }
    }

    /// Walk `BUFFER t` at the place of an operand, if the expression is that and
    /// no run placed it, with two or more databases.
    #[inline(never)]
    fn walk_buffer_phrase(&mut self, expr_id: ExprId, scope: ScopeId, mode: AccessMode) -> bool {
        let is_argument = matches!(
            self.driver().map(|driver| driver.at.place),
            Some(Place::Operand(Operand::BufferArgument, _))
        );
        if is_argument || self.buffer_phrase == Some(expr_id) || !self.is_buffer_phrase(expr_id) {
            return false;
        }
        let end = self.ctx.pools.expr(expr_id).span.end as usize;
        // No run decided a `BUFFER t` that is neither an attribute's handle nor
        // an argument of `RUN`.
        let operand = if self.ctx.source[end..].trim_start().starts_with(':') {
            Operand::BufferAttribute
        } else {
            Operand::BufferArgument
        };
        let outer = self.buffer_phrase.replace(expr_id);
        self.at_operand(operand, |walker| {
            walker.walk_expression(expr_id, scope, mode)
        });
        self.buffer_phrase = outer;
        true
    }

    /// Walk `BUFFER db.t`, which names a record and no field, if the
    /// expression is that.
    fn walk_buffer_record(&mut self, expr_id: ExprId, scope: ScopeId) -> bool {
        let is_record = self.ctx.schema.is_multi()
            && matches!(
                self.ctx.pools.expr(expr_id).kind,
                ExpressionKind::FieldAccess { .. }
            )
            && self.is_buffer_phrase(expr_id);
        if is_record {
            let expr = self.ctx.pools.expr(expr_id);
            let mut taken = false;
            self.at_operand(Operand::BufferAttribute, |walker| {
                taken = walker.resolve_db_qualified_record(expr, scope);
            });
            return taken;
        }
        false
    }

    /// Whether the expression is `BUFFER t`.
    fn is_buffer_phrase(&self, expr_id: ExprId) -> bool {
        let expr = self.ctx.pools.expr(expr_id);
        if !matches!(
            expr.kind,
            ExpressionKind::Identifier(_) | ExpressionKind::FieldAccess { .. }
        ) {
            return false;
        }
        // A tree built by hand can come with no source.
        let range = expr.span.start as usize..expr.span.end as usize;
        self.ctx.source.as_bytes().get(range).is_some_and(|text| {
            text.get(..6)
                .is_some_and(|word| word.eq_ignore_ascii_case(b"buffer"))
                && text.get(6).is_some_and(u8::is_ascii_whitespace)
        })
    }

    // ------------------------------------------------------------------
    // Resolution helpers
    // ------------------------------------------------------------------

    /// Resolve an `Identifier` in an **expression** position: records a
    /// `Resolution` at the wrapping [`Expression`]'s NodeId.
    fn resolve_expr_ident(
        &mut self,
        id: &Identifier,
        expr_id: NodeId,
        scope: ScopeId,
        namespaces: &[NamespaceId],
        mode: AccessMode,
    ) {
        let folded = self.fid(id);
        if let Some(folded) = folded {
            for &ns in namespaces {
                if let Some(sym) = self.tree.resolve(scope, ns, folded) {
                    self.references.insert(expr_id, Resolution::Resolved(sym));
                    self.note_default_record(sym, id.span);
                    self.bump_count(sym, mode);
                    if self.track_block_vars {
                        self.note_block_var_use(sym, scope, mode);
                    }
                    return;
                }
            }
        }
        // Inherited members, from a superclass or an implemented interface the
        // workspace index could answer for. Tried *after* the scope chain and
        // never before it: a member the class declares itself shadows the one it
        // inherits, and the local scope tree is the only thing that knows about
        // the former. Nothing happens here without a loaded index, so the
        // single-file answer is unchanged by construction.
        if let Some(class) = self.current_class {
            match self.lookup_inherited(class, namespaces, id) {
                InheritedLookup::Member(sym) => {
                    self.references.insert(expr_id, Resolution::Resolved(sym));
                    self.bump_count(sym, mode);
                    return;
                }
                InheritedLookup::Inaccessible => {
                    // `NotInScope` would claim there is no such symbol, which is
                    // false and is what LINT0001 renders. The member is declared;
                    // it is simply not exposed here, so the reason says exactly
                    // that and every rule skips it, until the access-check rule
                    // that should own the case exists.
                    self.references.insert(
                        expr_id,
                        Resolution::Unresolved {
                            name: self.atom_of_ident(id, folded),
                            reason: UnresolvedReason::PresentButUnusable,
                        },
                    );
                    return;
                }
                // Nothing inherited by this name: fall through to the fallbacks
                // below, so the answer is exactly today's.
                InheritedLookup::Absent => {}
            }
        }
        // Everything below asks the built-ins or the schema, which name things by
        // atom, and a miss records its name as one.
        let atom = self.atom_of_ident(id, folded);

        // Reserved lock / wait option keywords used as bare identifiers —
        // most commonly as arguments to dynamic query methods
        // (`hq:GET-FIRST(NO-LOCK, NO-WAIT)`). The parser admits them via
        // `can_be_identifier`; they are reserved words so they cannot be
        // user variables. Soft-resolve as External so LINT0001 stays silent
        // (#58 second-pass residual).
        // The window states are reserved words too, and built-in values.
        if is_lock_option(&atom)
            || matches!(
                atom.as_ref(),
                "window-maximized" | "window-minimized" | "window-normal"
            )
        {
            self.references.insert(
                expr_id,
                Resolution::Unresolved {
                    name: atom,
                    reason: UnresolvedReason::External,
                },
            );
            return;
        }

        // Fall back to the built-in ABL function registry. A locally declared
        // symbol always wins (checked above), so user shadowing is preserved;
        // only names that match no local declaration reach here. Built-ins are
        // defined by the runtime rather than this file, so they are recorded as
        // `External` — the same bucket used for USING imports and dynamic calls,
        // which every lint rule already skips. Without this, every call to a
        // built-in (`LENGTH`, `ENTRY`, `SUBSTRING`, ...) was reported as an
        // `undefined-symbol` false positive.
        //
        // This helper backs bare identifiers (Values/Buffers), function calls
        // (Functions/Procedures) and CAN-FIND (Buffers/Tables), so the fallback
        // applies to all three — intentionally: many built-ins are used without
        // parentheses (`TODAY`, `NOW`, `TIME`) and so parse as bare identifiers.
        // The cost is that a genuinely undefined name colliding with a built-in
        // function name is not flagged; that narrow false negative is an
        // accepted trade against the false-positive volume this eliminates.
        if oxabl_lexer::is_builtin_function(&atom) {
            if self.ctx.record_sites
                && namespaces.contains(&NamespaceId::Functions)
                && self.in_opaque_class()
            {
                self.symbols.record_maybe_member_call(expr_id);
            }
            self.references.insert(
                expr_id,
                Resolution::Unresolved {
                    name: atom,
                    reason: UnresolvedReason::External,
                },
            );
            return;
        }
        // Schema fallback: a bare table name in a buffer-capable position
        // (bare identifier / CAN-FIND — anything whose namespace list
        // includes `Buffers`) resolves to a synthesized default-buffer
        // symbol when the schema is loaded. Local declarations and built-ins
        // both win over the schema table, matching ABL shadowing rules.
        // Function calls (Functions/Procedures) never reach this fallback —
        // a call named like a table stays `NotInScope`.
        // The name may carry its database: `CAN-FIND(sports.customer ...)`.
        let is_multi = self.ctx.schema.is_multi();
        // `CAN-FIND` looks a record up without the values namespace.
        if is_multi
            && namespaces.contains(&NamespaceId::Values)
            && namespaces.contains(&NamespaceId::Buffers)
            && self.takes_field_of_scope(&atom)
            && self.resolve_field_over_tables((&atom, id), expr_id, scope, mode)
        {
            return;
        }
        if self.ctx.schema_loaded
            && namespaces.contains(&NamespaceId::Buffers)
            && is_multi
            && (atom.contains('.') || !self.ctx.schema.tables_named(&atom).is_empty())
            && self.resolve_multi_name(&atom, id, expr_id, mode)
        {
            return;
        }
        if self.ctx.schema_loaded
            && namespaces.contains(&NamespaceId::Buffers)
            && !is_multi
            && let Some((tid, table_atom)) = self.schema_table_of(&atom)
        {
            let bsym = self.synth_table_buffer_symbol(tid, &table_atom, id);
            self.references.insert(expr_id, Resolution::Resolved(bsym));
            self.bump_count(bsym, mode);
            // `CAN-FIND` looks a record up without the values namespace, and
            // leaves no record in scope.
            if namespaces.contains(&NamespaceId::Values) {
                self.open_record(tid);
            }
            return;
        }
        // Unqualified field fallback: ABL lets a field of a buffer in scope
        // be referenced by its bare name, without the `buffer.` qualifier —
        // the buffer is inferred from the enclosing block(s). This is
        // idiomatic inside a `FOR EACH ... BREAK BY buffer.field` block, where
        // the break field is named bare inside `FIRST-OF(field)` /
        // `LAST-OF(field)` (whose argument parses as a plain identifier
        // expression and lands here). Gated on `Buffers` being a candidate
        // namespace so call names (Functions/Procedures) never resolve as
        // fields, and tried only after local values, buffers, built-ins and
        // schema table names, so a real declaration always wins. An ambiguous
        // or unverifiable field is recorded with a reason no rule reports.
        if namespaces.contains(&NamespaceId::Buffers) {
            let reason = match self.resolve_bare_block_field(folded, &atom, id, scope) {
                BareField::Field(fsym) => {
                    self.references.insert(expr_id, Resolution::Resolved(fsym));
                    self.bump_count(fsym, mode);
                    return;
                }
                BareField::Ambiguous => Some(UnresolvedReason::PresentButUnusable),
                BareField::Unknown if self.ctx.schema_loaded => Some(UnresolvedReason::External),
                BareField::Unknown => Some(UnresolvedReason::NoSchema),
                BareField::Absent => None,
            };
            if let Some(reason) = reason {
                self.references
                    .insert(expr_id, Resolution::Unresolved { name: atom, reason });
                return;
            }
            // An abbreviated table name, tried last so that any field of a
            // record in scope wins over it.
            if self.ctx.schema_loaded
                && is_multi
                && self.resolve_multi_name(&atom, id, expr_id, mode)
            {
                return;
            }
            if self.ctx.schema_loaded
                && !is_multi
                && let Some(tid) = self.ctx.schema.resolve_table(&atom)
            {
                let bsym = self.synth_table_buffer_symbol(tid, &atom, id);
                self.references.insert(expr_id, Resolution::Resolved(bsym));
                self.bump_count(bsym, mode);
                if namespaces.contains(&NamespaceId::Values) {
                    self.open_record(tid);
                }
                return;
            }
        }
        self.references.insert(
            expr_id,
            Resolution::Unresolved {
                name: atom,
                reason: UnresolvedReason::NotInScope,
            },
        );
        self.note_miss_in_opaque_class(expr_id);
    }

    /// Note a `NotInScope` reference made inside a class with an opaque surface
    /// (see [`CrossFileState::opaque_surfaces`]): an ancestor whose members were
    /// not read may declare the name, so the miss proves nothing.
    ///
    /// With no index no ancestor is read, so any parent this file does not
    /// declare makes the surface opaque. No receiver is then tried as a type, so
    /// the miss is softened at once.
    fn note_miss_in_opaque_class(&mut self, expr_id: NodeId) {
        if !self.in_opaque_class() {
            return;
        }
        if self.ctx.index_loaded {
            self.cross_file_mut().opaque_misses.push(expr_id);
        } else {
            self.soften_unresolved_to_external(expr_id);
        }
    }

    /// Whether the walk is in a class with an opaque surface: an ancestor whose
    /// members were not read.
    fn in_opaque_class(&mut self) -> bool {
        let Some(class) = self.current_class else {
            return false;
        };
        if !self.ctx.index_loaded {
            return self.inherits_unread_parent(class);
        }
        self.walk_member_surface(class);
        self.cross_file_mut().opaque_surfaces.contains(&class)
    }

    /// Whether `class` inherits a parent this file does not declare, other than
    /// `Progress.Lang.Object`.
    fn inherits_unread_parent(&self, class: SymbolId) -> bool {
        let Some(parent) = self
            .symbols
            .supertypes(class)
            .and_then(|supers| supers.inherits.as_ref())
        else {
            return false;
        };
        !names_root_object(&ImportContext::default(), parent.name.as_written())
            && self
                .tree
                .resolve_name(ScopeId::ROOT, NamespaceId::Types, parent.name.as_atom())
                .is_none()
            && !self.builtin_parent_read(class)
    }

    /// Whether the parent class of `class` is a built-in type, for sure, whose members the
    /// catalog gives whole: its levels are read from the catalog, so they hide nothing.
    fn builtin_parent_read(&self, class: SymbolId) -> bool {
        self.symbols
            .resolved_supertypes(class)
            .iter()
            .any(|&parent| {
                self.symbols.get(parent).kind == SymbolKind::Class
                    && self.symbols.builtin_class(parent).is_some_and(|ty| {
                        let view = Catalog::shipped().ty(ty);
                        view.is_complete() && !view.is_generic()
                    })
            })
    }

    /// Soften every [`Self::note_miss_in_opaque_class`] reference that is still
    /// `NotInScope` after the walk to `External`.
    fn soften_opaque_misses(&mut self) {
        let Some(cf) = self.cross_file.as_mut() else {
            return;
        };
        for id in std::mem::take(&mut cf.opaque_misses) {
            self.soften_unresolved_to_external(id);
        }
    }

    /// Resolve a `USING` import and record the answer as a reference entry on
    /// the statement's own node id.
    ///
    /// That entry is the observable fact: a `USING` is a reference to a thing
    /// named at a use site, so it belongs in the `references` side table like
    /// any other, and the statement carries a `NodeId` and a `name_span`
    /// precisely so it can. The span over the qualified name is what a later
    /// diagnostic about an import nothing declares has to point at.
    ///
    /// Two deliberate silences:
    ///
    /// * **A wildcard import gets no entry at all.** `USING MyApp.*` names no
    ///   single class, so there is nothing for a reference to point *to*; its
    ///   effect is to widen [`Self::using_prefixes`], which
    ///   [`Self::collect_using_imports`] already did.
    /// * **With no index attached there is no entry either.** Today a `USING`
    ///   produces nothing here, and recording an `External` placeholder would
    ///   add a `references` row to every single-file analysis of every file that
    ///   imports anything — visible in the analyze envelope, on a run where
    ///   nothing was looked at.
    ///
    /// No count is bumped on a resolved import. An import is not a *use* of the
    /// class, and a future unused-import rule needs to be able to tell the
    /// difference.
    fn resolve_using(&mut self, id: NodeId, type_name: &str, name_span: Span, source: UsingSource) {
        self.note_site(name_span, SiteTarget::Using(id));
        if !self.ctx.index_loaded || type_name.ends_with('*') {
            return;
        }
        let span = VirtualSpan::new(name_span.start, name_span.end);
        // A `USING` name is always fully qualified as written — it is what
        // *defines* an import, so it is not resolved through other imports.
        let name = IndexName::new(type_name);
        let named = builtin_type_named(type_name);
        let builtin = named.filter(|ty| !Catalog::shipped().ty(*ty).is_generic());
        let native = is_progress_name(&name);
        let resolution = if source == UsingSource::Assembly {
            Resolution::Unresolved {
                name: name.as_atom().clone(),
                reason: UnresolvedReason::External,
            }
        } else if let Some(ty) = builtin.filter(|_| native) {
            // The AVM supplies it, whatever the workspace holds.
            Resolution::Resolved(self.builtin_type_symbol(ty))
        } else {
            match self.try_indexed_class(&name, span) {
                Some(TypeLookup::Indexed(sym)) => Resolution::Resolved(sym),
                Some(TypeLookup::Unknowable) => Resolution::Unresolved {
                    name: name.as_atom().clone(),
                    reason: UnresolvedReason::Unknowable,
                },
                Some(TypeLookup::Unusable) => Resolution::Unresolved {
                    name: name.as_atom().clone(),
                    reason: UnresolvedReason::PresentButUnusable,
                },
                // A qualified built-in name that no workspace file supplies.
                None if let Some(ty) = builtin => {
                    Resolution::Resolved(self.builtin_type_symbol(ty))
                }
                // `None` is the index's `NotFound`: an index was attached, it looked
                // on the configured paths, and no file declares this class. That is
                // a fact about the workspace, not a missing capability — unless there
                // were no paths to look on, which `absent_reason` handles.
                None => Resolution::Unresolved {
                    reason: if named.is_some() {
                        UnresolvedReason::External
                    } else {
                        self.absent_type_reason_at(type_name, name.as_atom(), name_span)
                    },
                    name: name.as_atom().clone(),
                },
                // `try_indexed_class` answers with these two states only; the arms
                // exist so a third would be a compile error rather than a silent
                // fall-through.
                Some(TypeLookup::Local(_))
                | Some(TypeLookup::Builtin(_))
                | Some(TypeLookup::BuiltinSure(_))
                | Some(TypeLookup::Dotnet(_))
                | Some(TypeLookup::External)
                | Some(TypeLookup::NotFound)
                | Some(TypeLookup::NotLooked) => {
                    return;
                }
            }
        };
        self.references.insert(id, resolution);
    }

    /// Resolve a literal `RUN` target — `RUN post-order.p`,
    /// `RUN "orders/recalc-total.p"`, `RUN some-internal-procedure` — and record
    /// the answer on the target's own node id.
    ///
    /// The order is not negotiable:
    ///
    /// 1. **The local `Procedures` namespace, and if it answers the index is not
    ///    asked at all.** An internal `PROCEDURE` declared in this file is what
    ///    `RUN its-name` means, full stop; consulting the workspace first — or
    ///    even as a tiebreak — would let a same-named program on the search path
    ///    hijack an internal call, and a wrong `RUN` link mis-attributes symbols
    ///    across the whole program graph.
    /// 2. The index, under the exactly-one-match rule it already implements. Two
    ///    files matching the name is [`IndexAnswer::Unknowable`], and this code
    ///    consumes that rather than re-deriving it: the tie-breaking the AVM does
    ///    (`.r`-versus-source precedence, working-directory-relative paths) is
    ///    exactly what the rule declines to imitate.
    ///
    /// Nothing is recorded without an index attached, which is what makes this a
    /// no-behavior-change addition: today a literal target produces no reference
    /// entry, and a run that asked no cross-file question must not grow one.
    /// That gate also covers step 1 deliberately — resolving the local procedure
    /// only when an index is present looks arbitrary, but the alternative is a
    /// `references` row (and, if a count were credited, a `read_count`) that
    /// appears and disappears with an unrelated flag. An index-dependent answer
    /// to a purely local question is the worse of the two.
    ///
    /// No count is bumped on a resolved target, for that same reason: a `RUN` of
    /// an internal procedure genuinely is a use of it, but crediting it here
    /// would make the same file report different `read_count`s with and without
    /// an index. Whether a procedure was ever run is a question for the unit that
    /// can answer it identically either way.
    fn resolve_run_target(
        &mut self,
        id: NodeId,
        raw: &str,
        name_span: Span,
        scope: ScopeId,
        in_handle: bool,
    ) {
        self.note_site(name_span, SiteTarget::Run(id));
        if !self.ctx.index_loaded {
            return;
        }
        if let Some(sym) = self.tree.resolve_name(scope, NamespaceId::Procedures, raw) {
            self.references.insert(id, Resolution::Resolved(sym));
            return;
        }
        let atom = fold_atom(raw);
        // An entry point in a running program, reached through a handle whose
        // value is a run-time fact. No file is named, so the index is not asked
        // and nothing is recorded for a dependency consumer.
        if in_handle {
            self.references.insert(
                id,
                Resolution::Unresolved {
                    reason: UnresolvedReason::Unknowable,
                    name: atom,
                },
            );
            return;
        }
        // Copied out so no borrow of `self` is held across the synthesis below.
        let index = self.ctx.index;
        let name = IndexName::new(raw);
        let span = VirtualSpan::new(name_span.start, name_span.end);
        let (resolution, located, internal_call) = match index.program(&name) {
            IndexAnswer::Found(file) => {
                let sym = self.indexed_program_symbol(&name, span, file);
                self.references.insert(id, Resolution::Resolved(sym));
                return;
            }
            // An index was attached and it searched every path entry: this is a
            // fact about the workspace — but only where a path search is the
            // mechanism the AVM itself would use. `run_miss_reason` is where the
            // two shapes it would not are held back.
            IndexAnswer::NotFound => (
                Resolution::Unresolved {
                    reason: self.run_miss_reason(raw, name.as_atom()),
                    name: name.as_atom().clone(),
                },
                None,
                // A bare name no file supplies is an internal procedure of a
                // running program, resolved at run time and never a compile
                // input, so a dependency consumer gets no row for it.
                is_bare_run_name(raw),
            ),
            // The program file is right there and oxabl could not parse it. It is
            // still the file this `RUN` depends on, so the dependency record
            // keeps it. The analysed file itself is not a dependency of itself,
            // and records nothing.
            IndexAnswer::Unusable => match index.located(LocateKind::Program, &name) {
                Located::Itself => {
                    self.references.insert(
                        id,
                        Resolution::Unresolved {
                            name: name.as_atom().clone(),
                            reason: UnresolvedReason::PresentButUnusable,
                        },
                    );
                    return;
                }
                located => (
                    Resolution::Unresolved {
                        name: name.as_atom().clone(),
                        reason: UnresolvedReason::PresentButUnusable,
                    },
                    match located {
                        Located::In(file) => Some(file),
                        _ => None,
                    },
                    false,
                ),
            },
            IndexAnswer::Unknowable => (
                Resolution::Unresolved {
                    name: name.as_atom().clone(),
                    reason: UnresolvedReason::Unknowable,
                },
                None,
                false,
            ),
        };
        if let Resolution::Unresolved { reason, .. } = &resolution
            && !internal_call
        {
            self.symbols.record_unlinked_run(UnlinkedRun {
                name: name.as_atom().clone(),
                reason: *reason,
                located,
                span,
            });
        }
        self.references.insert(id, resolution);
    }

    /// The synthesized `Procedures` symbol for an external program, minted on the
    /// first `RUN` that reaches it and shared by every later one.
    ///
    /// [`Symbol::synthesized`] carries the conventions, with the `RUN` site as
    /// the span. Staying out of the scope tree is especially load-bearing here: a
    /// program name like `orders/recalc-total.p` is not an ABL identifier at all,
    /// and it must be unreachable by ordinary name resolution rather than merely
    /// unlikely to be written.
    fn indexed_program_symbol(
        &mut self,
        name: &IndexName,
        use_span: VirtualSpan,
        file: IndexedFileId,
    ) -> SymbolId {
        if let Some(sym) = self
            .cross_file()
            .and_then(|cf| cf.synth_programs.get(name))
            .copied()
        {
            return sym;
        }
        let sym = self.symbols.insert(Symbol::synthesized(
            name.as_atom().clone(),
            NamespaceId::Procedures,
            SymbolKind::Procedure,
            use_span,
        ));
        self.symbols.record_program_file(sym, file);
        self.cross_file_mut()
            .synth_programs
            .insert(name.clone(), sym);
        sym
    }

    /// Record that a `RUN VALUE(<expr>)` target cannot be known statically.
    ///
    /// This is the canonical instance of the unknowable signal: no amount of
    /// indexing resolves a name the program computes at run time, which is
    /// precisely why it must be distinguishable from "searched for and absent" —
    /// a consumer may report the second and must never report the first.
    ///
    /// Anchored on the **statement's** node id, because a dynamic target has none
    /// of its own and the expression's id is already taken by the expression's
    /// own resolution. Gated on an attached index for the same reason as
    /// [`Self::resolve_run_target`]: unknowability does not depend on an index,
    /// but a run that looked at nothing should not grow its `references` table.
    fn record_computed_run_target(&mut self, stmt_id: NodeId, span: Span, in_handle: bool) {
        if !self.ctx.index_loaded {
            return;
        }
        // `RUN VALUE(x) IN h` names an entry point in a running program, not a
        // file, so it is not a dependency gap.
        if !in_handle {
            self.symbols.record_unlinked_run(UnlinkedRun {
                name: OxablAtom::from(COMPUTED_TARGET),
                reason: UnresolvedReason::Unknowable,
                located: None,
                span: VirtualSpan::new(span.start, span.end),
            });
        }
        self.references.insert(
            stmt_id,
            Resolution::Unresolved {
                name: OxablAtom::from(COMPUTED_TARGET),
                reason: UnresolvedReason::Unknowable,
            },
        );
    }

    /// Link every `DEFINE SHARED` consumer in this file to the file whose
    /// `DEFINE NEW [GLOBAL] SHARED` definition produces the same name.
    ///
    /// Runs **after** the statement walk, and that ordering is the whole reason
    /// this lives in the resolve pass rather than the declare pass. A `SHARED`
    /// name maps onto no path, so the index can only answer from files it has
    /// already read — which in practice means files a `RUN` in *this* file pulled
    /// in, and `RUN` targets are resolved by the walk. Asking during declare, or
    /// even mid-walk, would ask before the producer existed to be found, and
    /// would make the answer depend on whether the `DEFINE SHARED` happened to be
    /// written above or below the `RUN`.
    ///
    /// Records the link and nothing else. Notably absent: any comparison of the
    /// two declarations' types. See
    /// [`SymbolTable::shared_producer`](crate::SymbolTable::shared_producer).
    fn link_shared_consumers(&mut self) {
        if !self.ctx.index_loaded {
            return;
        }
        let index = self.ctx.index;
        // Collected first: the lookup borrows the symbol table immutably and the
        // record borrows it mutably. A `Vec` rather than a map because a file has
        // at most a handful of `SHARED` consumers and most have none — this
        // allocates only when one exists.
        let mut links: Vec<(SymbolId, IndexedFileId)> = Vec::new();
        for (sid, sym) in self.symbols.file_symbols() {
            if !sym.flags.contains(SymbolFlags::SHARED) {
                continue;
            }
            // A producer is not its own consumer. The two spellings are already
            // exclusive in the AST, so this is belt-and-braces — but a link from
            // a `NEW SHARED` declaration back to the file it was found in would
            // invent a cross-file relationship out of a single declaration.
            if sym
                .flags
                .intersects(SymbolFlags::NEW_SHARED | SymbolFlags::NEW_GLOBAL_SHARED)
            {
                continue;
            }
            // The symbol's name is already folded, and `shared_producer` derives
            // no path from it, so there is nothing here that needs the original
            // spelling.
            match index.shared_producer(&IndexName::new(&sym.name)) {
                IndexAnswer::Found(file) => links.push((sid, file)),
                // Nothing to link, and nothing to say about it: an unlinked
                // consumer is still a perfectly good local declaration, and two
                // producers is the same ambiguity the literal-`RUN` rule declines
                // to guess at.
                IndexAnswer::NotFound | IndexAnswer::Unusable | IndexAnswer::Unknowable => {}
            }
        }
        for (sid, file) in links {
            self.symbols.record_shared_producer(sid, file);
        }
    }

    /// Resolve a member named through a receiver (`obj:method()`, `obj:prop`)
    /// against the receiver's class, and record what the type-check pass needs
    /// to type it.
    ///
    /// The receiver class and role come from [`Self::receiver_class`]. A class
    /// of the analysed file offers its own members from its body scope, then
    /// what it inherits; a workspace class offers its surface from the index.
    /// A member the role cannot reach, or that no level declares, records
    /// [`UnresolvedReason::PresentButUnusable`], which no rule reports.
    ///
    /// A member that resolves but whose type oxabl does not know (a static
    /// member through an instance or the reverse, a class on an inheritance
    /// cycle, a method whose candidates may be incomplete) is marked with
    /// [`SymbolTable::mark_untyped_member`]: navigation still answers, and the
    /// type-check pass gives `Unknown`.
    fn resolve_member_reference(
        &mut self,
        object: ExprId,
        member: &Identifier,
        expr_id: NodeId,
        namespaces: &[NamespaceId],
        mode: AccessMode,
    ) {
        let Some((class, role)) = self.receiver_class(object) else {
            self.resolve_dotnet_member(object, member, expr_id);
            return;
        };
        if let Some(ty) = self.builtin_receiver(class) {
            let reference = MemberUse {
                member,
                expr_id,
                namespaces,
                mode,
            };
            if self.resolve_builtin_member((class, role, ty), &reference) {
                return;
            }
        }
        let folded = self.fid(member);
        let Some(sym) = self.lookup_member(class, role, folded, namespaces, member) else {
            self.references.insert(
                expr_id,
                Resolution::Unresolved {
                    name: self.atom_of_ident(member, folded),
                    reason: UnresolvedReason::PresentButUnusable,
                },
            );
            return;
        };
        self.references.insert(expr_id, Resolution::Resolved(sym));
        self.bump_count(sym, mode);
        let method = namespaces.contains(&NamespaceId::Functions);
        let wants_static = role == ReceiverRole::TypeName;
        let static_mismatch =
            self.symbols.overloads(sym).iter().any(|c| {
                self.symbols.overload_flags(c).contains(SymbolFlags::STATIC) != wants_static
            });
        if static_mismatch
            || self.class_on_cycle(class)
            || (method && self.method_set_open(class, member))
        {
            self.symbols.mark_untyped_member(expr_id);
        }
    }

    /// [`Self::resolve_member_reference`] of a member of a built-in type that is read by name,
    /// when the type has the member: the answer of [`Self::lookup_member`] for a receiver with no
    /// body in this file, found by ids and with no atom. `false` leaves every other case to the
    /// general path (a miss, which records the name, and every other receiver).
    #[inline(never)]
    fn resolve_builtin_member(
        &mut self,
        (class, role, ty): (SymbolId, ReceiverRole, BuiltinTypeId),
        reference: &MemberUse<'_>,
    ) -> bool {
        let &MemberUse {
            member,
            expr_id,
            namespaces,
            mode,
        } = reference;
        let (InheritedLookup::Member(sym), statics) =
            self.lookup_rows_with((class, ty, true), namespaces, member)
        else {
            return false;
        };
        self.references.insert(expr_id, Resolution::Resolved(sym));
        self.bump_count(sym, mode);
        // The set of a built-in member is its rows, whose static bits the lookup gave.
        let other = if role == ReceiverRole::TypeName {
            INSTANCE_ROWS
        } else {
            STATIC_ROWS
        };
        let static_mismatch = statics & other != 0;
        // The method set of a type read by name is open when the catalog does not have every
        // member of the type (`method_set_open`).
        let open = namespaces.contains(&NamespaceId::Functions)
            && !Catalog::shipped().ty(ty).is_complete();
        if static_mismatch || self.class_on_cycle(class) || open {
            self.symbols.mark_untyped_member(expr_id);
        }
        true
    }

    /// Resolve a member named through a receiver whose class is a type of the
    /// catalog of .NET types, and report it when no level of the type declares
    /// it (`SEM0004`).
    ///
    /// Silent without a catalog, for a receiver the catalog does not hold, and
    /// when the catalog lacks a base type or interface of the receiver's type:
    /// the member may be there. A found member is recorded on the node, and when
    /// its result is a type of the catalog the node is recorded as a value of
    /// that type, so a chain (`a:B():C`) is looked up one link at a time. Which
    /// receiver forms are .NET receivers is [`Self::dotnet_receiver`].
    fn resolve_dotnet_member(&mut self, object: ExprId, member: &Identifier, expr_id: NodeId) {
        let Some(catalog) = self.ctx.dotnet else {
            return;
        };
        let Some(receiver) = self.dotnet_receiver(object) else {
            return;
        };
        let name = self.ctx.pools.ident(*member);
        match judge_member(catalog, receiver, name) {
            MemberJudgement::Found {
                member: found,
                chain,
            } => {
                let facts = self.symbols.dotnet_facts_mut();
                facts.record_member(expr_id, found);
                if let Some(type_id) = chain {
                    facts.record_expr(
                        expr_id,
                        DotnetExpr {
                            type_id,
                            role: DotnetRole::Instance,
                        },
                    );
                }
            }
            MemberJudgement::Unknown => {
                if !self.symbols.dotnet_facts_mut().record_unknown(expr_id) {
                    return;
                }
                let type_name = catalog
                    .type_at(receiver.type_id)
                    .map_or("", |t| t.name.as_str());
                self.diagnostics.push(
                    Diagnostic::warning(
                        diagnostics::SEM0004,
                        format!("`{name}` is not a member of the .NET type `{type_name}`"),
                        resolve_span(self.ctx, identifier_span(member)),
                    )
                    .with_help(
                        "the catalog of .NET types lists no member of this name on the type or on \
                         any base type or interface; regenerate the catalog with `oxabl \
                         dotnet-catalog` if the assembly changed"
                            .to_string(),
                    ),
                );
            }
            MemberJudgement::Unjudged => {}
        }
    }

    /// The .NET type a receiver evaluates to or names, when the catalog holds
    /// it: a `NEW`, a type name, a member or call that returned one (all
    /// recorded as expressions), or a name whose declaration is typed with one.
    fn dotnet_receiver(&self, object: ExprId) -> Option<DotnetExpr> {
        let object = self.ctx.pools.expr(object);
        if let Some(recorded) = self.symbols.dotnet_expr(object.id) {
            return Some(recorded);
        }
        let Some(Resolution::Resolved(sym)) = self.references.get(object.id) else {
            return None;
        };
        self.symbols.dotnet_type(*sym).map(|type_id| DotnetExpr {
            type_id,
            role: DotnetRole::Instance,
        })
    }

    /// The member `atom` of `class` that `role` reaches, or `None`.
    ///
    /// For a method of a class of the analysed file, the inherited
    /// declarations of the name are recorded beside the class's own overload
    /// set ([`SymbolTable::inherited_candidates`]), so the pick sees both.
    fn lookup_member(
        &mut self,
        class: SymbolId,
        role: ReceiverRole,
        folded: Option<FoldedNameId>,
        namespaces: &[NamespaceId],
        use_site: &Identifier,
    ) -> Option<SymbolId> {
        let local = self.class_body_scope(class);
        // A member of another class of this file, or of a workspace class
        // reached from outside: only `PUBLIC` members.
        let outside = Some(class) != self.current_class;
        let public = |symbols: &SymbolTable, sym: SymbolId| {
            !outside || symbols.get(sym).flags.contains(SymbolFlags::PUBLIC)
        };
        let own = match (local, role, folded) {
            (
                Some(scope),
                ReceiverRole::Instance | ReceiverRole::TypeName | ReceiverRole::ThisObject,
                Some(folded),
            ) => namespaces
                .iter()
                .find_map(|&ns| self.tree.get(scope).get_in(ns, folded))
                .filter(|&sym| public(self.symbols, sym)),
            _ => None,
        };
        if let Some(own) = own {
            if namespaces.contains(&NamespaceId::Functions) {
                self.gather_inherited(class, own, use_site, local.is_some() && outside);
            }
            return Some(own);
        }
        match self.lookup_inherited(class, namespaces, use_site) {
            InheritedLookup::Member(sym) if local.is_none() || public(self.symbols, sym) => {
                Some(sym)
            }
            InheritedLookup::Member(_)
            | InheritedLookup::Inaccessible
            | InheritedLookup::Absent => None,
        }
    }

    /// Record the inherited declarations of the name of the local method
    /// `own` beside its own overload set. Nothing is minted when every
    /// inherited declaration has the parameter list of an own one: those are
    /// the methods the own ones override, and nothing reaches them.
    fn gather_inherited(
        &mut self,
        class: SymbolId,
        own: SymbolId,
        use_site: &Identifier,
        public_only: bool,
    ) {
        if !self.ctx.index_loaded || self.symbols.has_inherited_candidates(own) {
            return;
        }
        let atom = self.atom_of(use_site);
        self.walk_member_surface(class);
        if self
            .cross_file()
            .is_some_and(|cf| !cf.inherited.contains_key(&(class, atom.clone())))
        {
            self.read_surface_name(class, &atom);
        }
        let own_decls: SmallVec<[Option<Arc<[MemberParam]>>; 8]> = self
            .symbols
            .overloads(own)
            .iter()
            .map(|o| match o {
                Overload::Symbol(o) => self.symbols.method_param_decls(o).cloned(),
                Overload::Row(_) => None,
            })
            .collect();
        let shadowed = self.cross_file().is_none_or(|cf| {
            let levels = cf.surfaces.get(&class).map_or(&[][..], |s| &s.levels[..]);
            cf.inherited.get(&(class, atom)).is_none_or(|member| {
                member.namespace != NamespaceId::Functions
                    || member.candidates.iter().all(|c| match *c {
                        InheritedCandidate::Workspace { level, row, .. } => {
                            let params = &level_row(levels, level, row).0.params;
                            params.is_some() && own_decls.contains(params)
                        }
                        InheritedCandidate::Builtin { .. } => false,
                    })
            })
        });
        if shadowed {
            return;
        }
        if let InheritedLookup::Member(inherited) =
            self.lookup_inherited(class, &[NamespaceId::Functions], use_site)
            && (!public_only
                || self
                    .symbols
                    .get(inherited)
                    .flags
                    .contains(SymbolFlags::PUBLIC))
        {
            self.merge_inherited_candidates(own, inherited);
        }
    }

    /// Record the inherited declarations of a local method's name beside its
    /// own overload set, once. A declaration with the parameter list of an own
    /// one is the method it overrides, and is left out.
    fn merge_inherited_candidates(&mut self, own: SymbolId, inherited: SymbolId) {
        if self.symbols.has_inherited_candidates(own) {
            return;
        }
        let own_set = self.symbols.overloads(own);
        let inherited_set = self.symbols.overloads(inherited);
        let receiver = inherited_set.receiver();
        let extra: SmallVec<[Overload; 8]> = inherited_set
            .iter()
            .filter(|&c| {
                let Some(params) = self.symbols.overload_params(c, receiver) else {
                    return true;
                };
                !own_set.iter().any(|o| {
                    self.symbols
                        .overload_params(o, own_set.receiver())
                        .as_deref()
                        == Some(&*params)
                })
            })
            .collect();
        self.symbols
            .record_inherited_candidates(own, &extra, receiver);
    }

    /// An unqualified call of a method inside its class (`Score(1)`): gather
    /// the declarations the class inherits beside its own, so the call and
    /// `THIS-OBJECT:Score(1)` read one set, and mark the call when its
    /// candidates may be incomplete. Inside a static member the compiler
    /// picks from every candidate and then refuses an instance one, so a set
    /// with an instance candidate gives no type there.
    fn note_method_call(&mut self, expr_id: NodeId, name: &Identifier) {
        let Some(class) = self.current_class else {
            return;
        };
        let Some(Resolution::Resolved(sym)) = self.references.get(expr_id) else {
            return;
        };
        let sym = *sym;
        if !self.symbols.is_method(sym) {
            return;
        }
        if !self.symbols.get(sym).flags.contains(SymbolFlags::INHERITED) {
            self.gather_inherited(class, sym, name, false);
        }
        let instance_in_static = self.in_static
            && self
                .symbols
                .overloads(sym)
                .iter()
                .any(|c| !self.symbols.overload_flags(c).contains(SymbolFlags::STATIC));
        if instance_in_static || self.class_on_cycle(class) || self.method_set_open(class, name) {
            self.symbols.mark_untyped_member(expr_id);
        }
    }

    /// The class a receiver expression evaluates to, and how it reaches it.
    ///
    /// Reads only what the walk already recorded for the receiver node, so the
    /// receiver is always walked first. `None` when oxabl does not know the
    /// class: a handle, an unresolved name, a dynamic form. The symbol of a
    /// built-in class is a class like another: its members are read from the
    /// catalog.
    fn receiver_class(&mut self, object_id: ExprId) -> Option<(SymbolId, ReceiverRole)> {
        let object = self.ctx.pools.expr(object_id);
        let resolved = match self.references.get(object.id) {
            Some(Resolution::Resolved(sym)) => Some(*sym),
            _ => None,
        };
        let is_class = |symbols: &SymbolTable, sym: SymbolId| {
            matches!(
                symbols.get(sym).kind,
                SymbolKind::Class | SymbolKind::Interface
            )
        };
        let class_type = |symbols: &SymbolTable, sym: SymbolId| match symbols.get(sym).data_type {
            Some(ResolvedType::Class(class)) => Some(class),
            _ => None,
        };
        match &object.kind {
            ExpressionKind::New { .. } => resolved
                .filter(|&sym| is_class(self.symbols, sym))
                .map(|sym| (sym, ReceiverRole::Instance)),
            ExpressionKind::FunctionCall { .. } => self
                .symbols
                .expr_class(object.id)
                .map(|class| (class, ReceiverRole::Instance)),
            ExpressionKind::MemberAccess { .. } => {
                let sym = resolved?;
                if self.symbols.is_untyped_member(object.id) {
                    return None;
                }
                class_type(self.symbols, sym).map(|class| (class, ReceiverRole::Instance))
            }
            ExpressionKind::MethodCall { arguments, .. } => {
                let sym = resolved?;
                if self.symbols.is_untyped_member(object.id) {
                    return None;
                }
                // The argument types are not known yet: only a pick that the
                // count alone, or an agreement of the candidates, settles.
                let args = vec![ResolvedType::Unknown; arguments.len()];
                match crate::overload::call_type(self.symbols, sym, &args) {
                    ResolvedType::Class(class) => Some((class, ReceiverRole::Instance)),
                    _ => None,
                }
            }
            ExpressionKind::Identifier(id) => {
                if let Some(class) = self.symbols.expr_class(object.id) {
                    return Some((class, ReceiverRole::ThisObject));
                }
                let id_name = self.ctx.pools.ident(*id);
                if id_name.eq_ignore_ascii_case("super") {
                    return self.super_receiver(resolved);
                }
                match resolved {
                    Some(sym) if is_class(self.symbols, sym) => Some((sym, ReceiverRole::TypeName)),
                    Some(sym) => class_type(self.symbols, sym).map(|c| (c, ReceiverRole::Instance)),
                    None => self.local_type_receiver(id_name),
                }
            }
            ExpressionKind::FieldAccess { .. } => match resolved {
                Some(sym) if is_class(self.symbols, sym) => Some((sym, ReceiverRole::TypeName)),
                Some(sym) => class_type(self.symbols, sym).map(|c| (c, ReceiverRole::Instance)),
                None => None,
            },
            _ => None,
        }
    }

    /// `SUPER` as a receiver: the class of the body, whose lookup starts at
    /// its parent. `None` outside a class body and in a class with no
    /// `INHERITS`.
    fn super_receiver(&self, resolved: Option<SymbolId>) -> Option<(SymbolId, ReceiverRole)> {
        let builtin = resolved.is_some_and(|sym| self.symbols.get(sym).kind == SymbolKind::BuiltIn);
        let class = self.current_class.filter(|_| builtin)?;
        self.symbols
            .supertypes(class)
            .and_then(|s| s.inherits.as_ref())
            .map(|_| (class, ReceiverRole::Super))
    }

    /// A bare receiver name that resolved to nothing in the value namespaces
    /// and names a class of this file: a static `Cls:Member`.
    fn local_type_receiver(&self, raw: &str) -> Option<(SymbolId, ReceiverRole)> {
        self.tree
            .resolve_name(ScopeId::ROOT, NamespaceId::Types, raw)
            .map(|sym| (sym, ReceiverRole::TypeName))
    }

    /// The body scope of a class or interface declared in this file, or
    /// `None` for a class synthesized from the index.
    fn class_body_scope(&mut self, class: SymbolId) -> Option<ScopeId> {
        if let Some(found) = self.cross_file().and_then(|cf| cf.class_scopes.get(&class)) {
            return *found;
        }
        // A built-in type has no body in this file: no memo for it.
        if self.builtin_receiver(class).is_some() {
            return None;
        }
        let declaration = self.symbols.get(class).declaration;
        let scope = (declaration != NodeId::DUMMY)
            .then(|| {
                self.tree
                    .iter()
                    .find(|(_, s)| {
                        s.owner_node() == declaration
                            && matches!(s.kind(), ScopeKind::Class | ScopeKind::Interface)
                    })
                    .map(|(id, _)| id)
            })
            .flatten();
        self.cross_file_mut().class_scopes.insert(class, scope);
        scope
    }

    /// Whether every member of `class` has the type `Unknown`, because its
    /// inheritance chain is a cycle and does not compile.
    fn class_on_cycle(&mut self, class: SymbolId) -> bool {
        if !self.ctx.index_loaded {
            return false;
        }
        self.walk_member_surface(class);
        self.cross_file()
            .is_some_and(|cf| cf.cyclic_classes.contains(&class))
    }

    /// Whether the method `atom` of `class` may have candidates oxabl did not
    /// see, so that a call may reach a declaration it does not know.
    fn method_set_open(&mut self, class: SymbolId, name: &Identifier) -> bool {
        // A built-in type is read by name: its set is whole when the catalog has every member
        // that the type has at run time.
        if let Some(ty) = self.builtin_receiver(class) {
            return !Catalog::shipped().ty(ty).is_complete();
        }
        let symbol = self.symbols.get(class);
        let needs_interfaces =
            symbol.kind == SymbolKind::Interface || symbol.flags.contains(SymbolFlags::ABSTRACT);
        let local = self.class_body_scope(class).is_some();
        if local
            && (self.ctx.source_context.is_include_fragment()
                || self
                    .cross_file()
                    .is_some_and(|cf| cf.partial_local_classes.contains(&class)))
        {
            return true;
        }
        if !self.ctx.index_loaded {
            if !local {
                return false;
            }
            if self.symbols.has_resolved_supertypes() {
                self.local_builtin_tails(class);
            }
            return self.local_supertypes_unread_kept(class, needs_interfaces)
                || self.builtin_levels_open(class, name);
        }
        self.walk_member_surface(class);
        let Some(cf) = self.cross_file() else {
            return false;
        };
        cf.opaque_surfaces.contains(&class)
            || cf.partial_surfaces.contains(&class)
            || cf.cyclic_classes.contains(&class)
            || (needs_interfaces && cf.unread_supertypes.contains(&class))
            || self.builtin_levels_open(class, name)
    }

    /// Whether a built-in level of `class` leaves the method set of `atom` open. A file with no
    /// built-in state has no tail and no built-in candidate.
    #[inline]
    fn builtin_levels_open(&self, class: SymbolId, name: &Identifier) -> bool {
        self.cross_file().is_some_and(|cf| cf.builtin.is_some())
            && (self.tails_open(class) || self.entry_open(class, name))
    }

    /// The one built-in level of `class`, when it has one and it is not an enum: a class of the
    /// file whose surface past its own body is that type alone.
    #[inline]
    fn single_plain_tail(&self, class: SymbolId) -> Option<BuiltinTypeId> {
        let tails = self.builtin_run()?.tails(class)?;
        let [ty] = tails.types.as_slice() else {
            return None;
        };
        let view = Catalog::shipped().ty(*ty);
        let plain = !tails.user_enum
            && !tails.workspace
            && view.kind() != ClassKind::Enum
            && !view.is_flags_enum();
        plain.then_some(*ty)
    }

    /// Whether the surface of `class` holds a built-in ancestor whose members the catalog does
    /// not give whole, or a generic one: another method may be a candidate of any name.
    fn tails_open(&self, class: SymbolId) -> bool {
        let Some(tails) = self
            .cross_file()
            .and_then(|cf| cf.builtin.as_deref())
            .and_then(|run| run.tails(class))
        else {
            return false;
        };
        let catalog = Catalog::shipped();
        tails.types.iter().any(|&ty| {
            let view = catalog.ty(ty);
            !view.is_complete() || view.is_generic()
        })
    }

    /// Whether two declarations of the method `atom` of `class` are ones that oxabl cannot tell
    /// from one overload of the other.
    fn entry_open(&self, class: SymbolId, name: &Identifier) -> bool {
        // Only a built-in level can make two declarations of a name unclear. The entries are
        // keyed by atom: one is made only when there are entries to read.
        self.cross_file().is_some_and(|cf| {
            cf.builtin.is_some()
                && !cf.inherited.is_empty()
                && cf
                    .inherited
                    .get(&(class, self.atom_of(name)))
                    .is_some_and(|member| member.open)
        })
    }

    /// With no index: whether a supertype of the local `class` is not
    /// declared in this file. Interfaces count only for an interface or an
    /// abstract class, which need not declare their interfaces' methods.
    /// [`Self::local_supertypes_unread`], kept for the last class.
    fn local_supertypes_unread_kept(&mut self, class: SymbolId, interfaces: bool) -> bool {
        if let Some((kept, asked, unread)) = self.last_unread_supertypes
            && kept == class
            && asked == interfaces
        {
            debug_assert_eq!(unread, self.local_supertypes_unread(class, interfaces));
            return unread;
        }
        let unread = self.local_supertypes_unread(class, interfaces);
        self.last_unread_supertypes = Some((class, interfaces, unread));
        unread
    }

    fn local_supertypes_unread(&self, class: SymbolId, interfaces: bool) -> bool {
        if self.inherits_unread_parent(class) {
            return true;
        }
        if !interfaces {
            return false;
        }
        self.symbols.supertypes(class).is_some_and(|supers| {
            supers.implements.iter().any(|s| {
                self.tree
                    .resolve_name(ScopeId::ROOT, NamespaceId::Types, s.name.as_atom())
                    .is_none()
                    && !self.builtin_interface_read(class, s.name.as_written())
            })
        })
    }

    /// Whether the interface that `class` implements under the written name `written` is a
    /// built-in type, for sure, whose members the catalog gives whole.
    fn builtin_interface_read(&self, class: SymbolId, written: &str) -> bool {
        let simple = written.rsplit('.').next().unwrap_or(written);
        self.symbols
            .resolved_supertypes(class)
            .iter()
            .any(|&parent| {
                self.symbols.builtin_class(parent).is_some_and(|ty| {
                    let view = Catalog::shipped().ty(ty);
                    let name = view.name();
                    view.is_complete()
                        && !view.is_generic()
                        && name
                            .rsplit('.')
                            .next()
                            .is_some_and(|last| last.eq_ignore_ascii_case(simple))
                })
            })
    }

    /// A receiver identifier that resolved to nothing local may still be a
    /// *type* name — a `USING`-imported class used as a static receiver. Try the
    /// workspace before [`Self::soften_unresolved_to_external`] files it as
    /// "we did not look".
    ///
    /// Acts **only** on a `NotInScope` entry, which is what makes it invisible to
    /// every rule: on the receiver path a `NotInScope` is unconditionally
    /// softened to `External` one line later, so overwriting it cannot change
    /// what any rule sees. A `NoSchema` or already-`External` entry is left
    /// alone for the same reason inverted — those *do* reach a rule, and quietly
    /// resolving one would remove a finding, which is as much a behavior change
    /// as adding one.
    ///
    /// Every non-hit answer is left in place, so the softening still produces
    /// today's `External`. A receiver that is not a type is very often a dynamic
    /// handle, and "no such class in the workspace" is the wrong thing to say
    /// about one.
    ///
    /// With `record`, the answer is also recorded as a class-naming site, for
    /// the edge set. A hit always is. A miss is only when a `USING` in this file
    /// could have supplied the name: with none, the only class a bare receiver
    /// can name is one in the unnamed package, and an unresolved bare name is far
    /// more often something the scope model does not see than a missing class.
    /// Even with a `USING`, a miss is dropped for a name that
    /// [`Self::receiver_is_no_class`] knows is not one.
    fn try_receiver_type(
        &mut self,
        expr_id: NodeId,
        raw: &str,
        scope: ScopeId,
        use_span: VirtualSpan,
        record: bool,
    ) {
        if !matches!(
            self.references.get(expr_id),
            Some(Resolution::Unresolved {
                reason: UnresolvedReason::NotInScope,
                ..
            })
        ) {
            return;
        }
        let lookup = self.resolve_receiver_type(expr_id, raw, scope, use_span);
        if !record {
            return;
        }
        if lookup == TypeLookup::NotFound {
            let could_be_imported = !self.imports().is_empty();
            if !could_be_imported || self.receiver_is_no_class(raw, scope) {
                return;
            }
            // A bare name may be a member inherited from a workspace parent the
            // index could not supply. That parent's own row already tells a
            // consumer the class is incomplete, so a second row here adds noise.
            // A dotted name is never an inherited member, so the guard is not
            // applied to it.
            if self.inherits_from_unknown_type() {
                return;
            }
        }
        self.note_class_site(raw, lookup, use_span);
    }

    /// A dotted receiver (`pkg.Util:Two()`) parses as a field access, so it is a
    /// type name only when it did not resolve as one: `customer.name:LABEL` is a
    /// buffer field and stays one.
    ///
    /// A plain miss is recorded only under a loaded schema. Without one every
    /// `table.field` is unresolved too, and the two shapes cannot be told apart,
    /// so a miss would report a field as a missing class. A chain whose first
    /// segment this file declares as a buffer, table or value is a field of it
    /// whether or not the field resolved, and is never a package.
    fn try_dotted_receiver_type(&mut self, expr: &Expression, scope: ScopeId) {
        if matches!(self.references.get(expr.id), Some(Resolution::Resolved(_))) {
            return;
        }
        let Some(raw) = dotted_name(expr, self.ctx.pools) else {
            return;
        };
        let first = fold_atom(raw.split('.').next().unwrap_or_default());
        if [
            NamespaceId::Buffers,
            NamespaceId::Tables,
            NamespaceId::Values,
        ]
        .iter()
        .any(|ns| self.tree.resolve_name(scope, *ns, &first).is_some())
            || (self.ctx.schema_loaded
                && (!self.ctx.schema.tables_named(&first).is_empty()
                    || self.ctx.schema.database_named(&first).is_some()))
        {
            return;
        }
        let span = VirtualSpan::new(expr.span.start, expr.span.end);
        let lookup = self.resolve_receiver_type(expr.id, &raw, scope, span);
        if matches!(
            lookup,
            TypeLookup::Builtin(_) | TypeLookup::BuiltinSure(_) | TypeLookup::Dotnet(_)
        ) || is_system_namespace(&fold_atom(&raw))
        {
            self.soften_package_receiver(expr);
        }
        if lookup == TypeLookup::NotFound
            && (!self.ctx.schema_loaded || self.receiver_is_no_class(&raw, scope))
        {
            return;
        }
        self.note_class_site(&raw, lookup, span);
    }

    /// Whether the receiver `raw`, bare or dotted, is known to be something other
    /// than a class, so that failing to find a class by that name is no gap in the
    /// workspace.
    ///
    /// Called only on a miss. A name the workspace does supply is a class
    /// whatever else it looks like, which is why none of these checks runs ahead
    /// of the lookup. The receiver is not a class when:
    ///
    /// * its first segment is bound as a frame in scope, or follows a keyword that
    ///   introduces a query, frame, buffer or widget anywhere in the file
    ///   (`QUERY q`, `FRAME f`, `NEW BUFFER nb`) — the parser drops that keyword
    ///   and the scope tree has no entry for a query;
    /// * under a loaded schema, its first segment is a table, or its second is
    ///   one (`db.table.field`).
    fn receiver_is_no_class(&mut self, raw: &str, scope: ScopeId) -> bool {
        let mut segments = raw.split('.');
        let first = fold_atom(segments.next().unwrap_or_default());
        if [
            NamespaceId::Buffers,
            NamespaceId::Tables,
            NamespaceId::Values,
            NamespaceId::Frames,
        ]
        .iter()
        .any(|ns| self.tree.resolve_name(scope, *ns, &first).is_some())
        {
            return true;
        }
        if self.ctx.schema_loaded {
            let schema = self.ctx.schema;
            if !schema.tables_named(&first).is_empty()
                || schema.database_named(&first).is_some()
                || segments
                    .next()
                    .is_some_and(|second| !schema.tables_named(&fold_atom(second)).is_empty())
            {
                return true;
            }
        }
        self.follows_widget_keyword(&first)
    }

    /// Whether the file writes the folded name `name` straight after a keyword
    /// that introduces a query, frame, buffer, temp-table or widget.
    fn follows_widget_keyword(&mut self, name: &OxablAtom) -> bool {
        if self.cross_file().is_none_or(|cf| cf.widget_names.is_none()) {
            let names = names_after_widget_keywords(self.ctx.source, self.ctx.tokens);
            self.cross_file_mut().widget_names = Some(names);
        }
        self.cross_file()
            .and_then(|cf| cf.widget_names.as_ref())
            .is_some_and(|names| names.contains(name))
    }

    /// Whether the class being walked inherits, however far up, from a workspace
    /// type the index could not supply. Its members are then not all known. A
    /// shipped parent does not count: it is not the workspace's to supply.
    fn inherits_from_unknown_type(&mut self) -> bool {
        let Some(class) = self.current_class else {
            return false;
        };
        self.walk_member_surface(class);
        self.cross_file()
            .is_some_and(|cf| cf.incomplete_surfaces.contains(&class))
    }

    /// Resolve a receiver as a type name, and link the receiver when the
    /// workspace supplies it. A locally declared class is left as it is: its
    /// members are in the scope tree, and it is no dependency.
    fn resolve_receiver_type(
        &mut self,
        expr_id: NodeId,
        raw: &str,
        scope: ScopeId,
        use_span: VirtualSpan,
    ) -> TypeLookup {
        if let Some(sym) = self.tree.resolve_name(scope, NamespaceId::Types, raw) {
            return TypeLookup::Local(sym);
        }
        let lookup = self.resolve_type_in_workspace(raw, use_span);
        match lookup {
            TypeLookup::Indexed(sym) | TypeLookup::BuiltinSure(sym) => {
                self.references.insert(expr_id, Resolution::Resolved(sym));
            }
            // A static member of a .NET type: the receiver names the type.
            TypeLookup::Dotnet(type_id) => self.symbols.dotnet_facts_mut().record_expr(
                expr_id,
                DotnetExpr {
                    type_id,
                    role: DotnetRole::TypeName,
                },
            ),
            _ => {}
        }
        lookup
    }

    /// Resolve a bare identifier as an unqualified field of a record in scope.
    ///
    /// ABL lets a field be named without its buffer when the compiler can tell
    /// which buffer is meant. The rule modelled here:
    ///
    /// * **Candidates** are the buffers bound in `scope` and its ancestors:
    ///   `FOR EACH` buffers (bound in the loop's block scope, so the record
    ///   phrase's buffer is the nearest), `DEFINE BUFFER` and parameter
    ///   buffers, and temp-tables, whose default buffer is always available.
    ///   Schema-backed and temp-table-backed buffers are searched alike.
    /// * **The nearest level wins.** Scopes are searched innermost first; the
    ///   first scope where any candidate has the field decides.
    /// * **Ambiguity is never resolved.** Two different records at that level
    ///   with the field is a compile error in ABL, so the answer is
    ///   [`BareField::Ambiguous`], not the first match. Buffers for the same
    ///   record count once. An exact name beats an abbreviation.
    /// * **An unknown record blocks the answer.** A buffer whose table is not in
    ///   the schema (or with no schema loaded) may have the field too, so a hit
    ///   at or beyond its level is [`BareField::Unknown`].
    fn resolve_bare_block_field(
        &mut self,
        name: Option<FoldedNameId>,
        atom: &OxablAtom,
        id: &Identifier,
        scope: ScopeId,
    ) -> BareField {
        let (record, hit) = match self.find_bare_field((name, atom), scope) {
            FoundField::Unique(record, hit) => (record, hit),
            FoundField::Ambiguous => return BareField::Ambiguous,
            FoundField::Unknown => return BareField::Unknown,
            FoundField::Absent => return BareField::Absent,
        };
        let sym = self.field_hit_symbol(hit.clone(), atom, id);
        // A temp-table's copy of a database field is not the database field:
        // navigation needs the temp-table.
        if let (Some(RecordSource::TempTable(tt)), FieldHit::Schema(table, _)) = (record, hit) {
            self.note_copied_field(table, self.ctx.pools.ident(*id), id.span);
            if self.ctx.record_sites {
                self.symbols
                    .record_like_field_owner(identifier_span(id), tt);
            }
        }
        BareField::Field(sym)
    }

    /// The record that has the field, with no symbol made for it.
    fn find_bare_field(
        &mut self,
        (name, atom): (Option<FoldedNameId>, &OxablAtom),
        scope: ScopeId,
    ) -> FoundField {
        let mut opaque = false;
        for sid in self.tree.ancestors(scope) {
            if self
                .tree
                .get(sid)
                .bindings
                .get(NamespaceId::Buffers)
                .is_none()
            {
                continue;
            }
            let bare_fields = &mut self.lazy.get_or_insert_with(Default::default).bare_fields;
            let entry = bare_fields
                .entry(sid)
                .or_insert_with(|| build_scope_bare_fields(self.tree, self.symbols, sid));
            opaque |= entry.opaque;
            let found = lookup_bare_in_scope(
                entry,
                (name, atom),
                self.ctx.schema,
                self.tree,
                self.symbols,
            );
            match found {
                ScopeBareMatch::None => continue,
                _ if opaque => return FoundField::Unknown,
                ScopeBareMatch::Unique(record, hit) => {
                    return FoundField::Unique(Some(record), hit);
                }
                ScopeBareMatch::Ambiguous => return FoundField::Ambiguous,
            }
        }
        if self.under_not_known_record(scope) {
            return FoundField::Unknown;
        }
        self.field_of_scoped_record(name, atom)
    }

    /// The field of a record that an earlier statement put in scope. Only a
    /// name that no buffer of a block has comes here.
    fn field_of_scoped_record(&self, name: Option<FoldedNameId>, atom: &OxablAtom) -> FoundField {
        let Some(lazy) = &self.lazy else {
            return FoundField::Absent;
        };
        let look = |records| {
            lookup_bare_in_scope(
                records,
                (name, atom),
                self.ctx.schema,
                self.tree,
                self.symbols,
            )
        };
        let found = look(lazy.record_scope.visible());
        match found {
            ScopeBareMatch::None
                if !matches!(look(lazy.record_scope.maybe()), ScopeBareMatch::None) =>
            {
                FoundField::Unknown
            }
            ScopeBareMatch::None => FoundField::Absent,
            ScopeBareMatch::Unique(_, hit) => FoundField::Unique(None, hit),
            ScopeBareMatch::Ambiguous => FoundField::Ambiguous,
        }
    }

    /// The schema table that a block header, a trigger or `CAN-FIND` names, for
    /// the records in scope. No use of it is kept.
    fn scoped_table(&mut self, written: &str) -> Option<TableId> {
        if !self.ctx.schema_loaded {
            return None;
        }
        if self.ctx.schema.is_multi() {
            return self.certain_table(written);
        }
        [Some(written), strip_db_qualifier(written)]
            .into_iter()
            .flatten()
            .find_map(|name| self.ctx.schema.resolve_table(&fold_atom(name)))
    }

    fn records_in_scope(&mut self) -> &mut RecordScope {
        &mut self.lazy.get_or_insert_with(Default::default).record_scope
    }

    /// What [`Self::leave_record_depth`] takes. Without a schema no set is
    /// kept, so a block allocates nothing.
    #[inline(always)]
    fn record_depth(&mut self) -> Option<usize> {
        self.ctx
            .schema_loaded
            .then(|| self.records_in_scope().strong_depth())
    }

    /// End the records that the blocks entered since `depth` hold.
    #[inline(always)]
    fn leave_record_depth(&mut self, depth: Option<usize>) {
        if let Some(depth) = depth {
            self.records_in_scope().leave_strong(depth);
        }
    }

    /// Walk a routine, which starts with no record in scope.
    fn in_record_routine(&mut self, walk: impl FnOnce(&mut Self)) {
        if !self.ctx.schema_loaded {
            return walk(self);
        }
        let outer = self.records_in_scope().enter_routine();
        walk(self);
        self.records_in_scope().leave_routine(outer);
    }

    /// A statement here put the default buffer of `table` in scope, with one
    /// database. [`Self::scope_bound_record`] does it for two or more.
    fn open_record(&mut self, table: TableId) {
        if self.reads_table_words() {
            self.records_in_scope().open(table);
        }
    }

    /// A qualified field `table.field` puts the record in scope in a routine.
    /// In the main block the compiler refuses one that has no record.
    fn open_record_of_field(&mut self, table: TableId) {
        if self.reads_table_words() && self.records_in_scope().in_routine() {
            self.open_record(table);
        }
    }

    /// The table of a database trigger, `table` or, for `ASSIGN`, `table.field`.
    fn trigger_record(
        &mut self,
        event: DbTriggerEvent,
        target: &Identifier,
        scope: ScopeId,
    ) -> Option<TableId> {
        let text = self.ctx.pools.ident(*target);
        let name = match (event, text.rsplit_once('.')) {
            (DbTriggerEvent::Assign, Some((table, _))) => table,
            _ => text,
        };
        if self.is_local_name(name, scope) {
            return None;
        }
        self.scoped_table(name)
    }

    /// The `WHERE` of `CAN-FIND` reads the fields of its record, which is in
    /// scope there only.
    fn with_can_find_record(
        &mut self,
        buffer: &Identifier,
        scope: ScopeId,
        walk: impl FnOnce(&mut Self),
    ) {
        let text = self.ctx.pools.ident(*buffer);
        let table = self
            .scoped_table(text)
            .filter(|_| !self.is_local_name(text, scope));
        let Some(table) = table else {
            return walk(self);
        };
        let depth = self.records_in_scope().strong_depth();
        self.records_in_scope().enter_strong(table);
        walk(self);
        self.records_in_scope().leave_strong(depth);
    }

    /// The record phrases and the clauses of an `OPEN QUERY`. Each phrase puts
    /// its record in scope for its own `WHERE` and for what follows it.
    fn walk_query(
        &mut self,
        records: QueryRecordList,
        by: ExprList,
        max_rows: Option<ExprId>,
        scope: ScopeId,
    ) {
        let pools = self.ctx.pools;
        let outer = self.in_unread_record;
        let namespaces = [NamespaceId::Buffers, NamespaceId::Tables];
        for record in pools.stmts.query_records(records) {
            for name in std::iter::once(&record.name).chain(record.of.as_ref()) {
                self.resolve_record_ident(name, scope, &namespaces, AccessMode::Read);
                self.in_unread_record |= !self.is_known_record(name, scope);
            }
            if let Some(w) = record.where_clause {
                self.walk_expression(w, scope, AccessMode::Read);
            }
        }
        for &e in pools.exprs(by).iter().chain(max_rows.iter()) {
            self.walk_expression(e, scope, AccessMode::Read);
        }
        self.in_unread_record = outer;
    }

    fn is_known_record(&mut self, name: &Identifier, scope: ScopeId) -> bool {
        let namespaces = [NamespaceId::Buffers, NamespaceId::Tables];
        match self.lookup_statement_ident(name, scope, &namespaces) {
            Some(sym) => {
                !self.symbols.is_not_known(sym)
                    && (self.ctx.schema_loaded || self.has_read_fields(sym))
            }
            None => self.scoped_table(self.ctx.pools.ident(*name)).is_some(),
        }
    }

    /// With no schema, whether oxabl still has every field of the record
    /// `buffer`: a metaschema table, or a temp-table that copies no unread one.
    fn has_read_fields(&self, buffer: SymbolId) -> bool {
        let mut record = buffer;
        // A `LIKE` chain is short; the bound only guards a malformed cycle.
        for _ in 0..=8 {
            if self.symbols.is_unlinked(record) {
                return false;
            }
            let table = match self.symbols.record_source(record) {
                Some(RecordSource::TempTable(table)) => table,
                Some(RecordSource::Schema(_)) => return true,
                None => return false,
            };
            if self.symbols.is_unlinked(table) {
                return false;
            }
            match self.symbols.temp_table_like(table) {
                Some(RecordSource::TempTable(like)) => record = like,
                Some(RecordSource::Schema(_)) | None => return true,
            }
        }
        true
    }

    /// Walk a place where the compiler has a record of each of `names`. With no
    /// schema, a bare name there can be a field that oxabl has not read.
    fn with_unread_records<'n>(
        &mut self,
        names: impl IntoIterator<Item = &'n Identifier>,
        scope: ScopeId,
        walk: impl FnOnce(&mut Self),
    ) {
        let outer = self.in_unread_record;
        if !self.ctx.schema_loaded {
            for name in names {
                self.in_unread_record |= !self.is_known_record(name, scope);
            }
        }
        walk(self);
        self.in_unread_record = outer;
    }

    /// The records of a `FOR` header stay in scope after its block.
    fn scope_for_records(&mut self, buffer: &Identifier, joins: JoinRecordList, block: ScopeId) {
        if !self.ctx.schema_loaded {
            return;
        }
        let records = self.ctx.pools.stmts.join_records(joins);
        for name in std::iter::once(buffer).chain(records.iter().map(|join| &join.name)) {
            let namespaces = [NamespaceId::Buffers, NamespaceId::Tables];
            let table = match self.lookup_statement_ident(name, block, &namespaces) {
                // The buffer that a `FOR` declared for the table itself.
                Some(sym) => {
                    let symbol = self.symbols.get(sym);
                    let own = symbol.flags.contains(SymbolFlags::DEFAULT_RECORD);
                    symbol.table_id.filter(|_| own)
                }
                None => self.scoped_table(self.ctx.pools.ident(*name)),
            };
            if let Some(table) = table {
                self.records_in_scope().open(table);
            }
        }
    }

    /// The records of a `DO` or `REPEAT` header: `FOR` holds its buffer for the
    /// block, `PRESELECT` does not.
    #[inline(always)]
    fn scope_header_records(&mut self, records: HeaderRecordList, block: ScopeId) {
        if self.ctx.schema_loaded {
            self.scope_loaded_header_records(records, block);
        }
    }

    fn scope_loaded_header_records(&mut self, records: HeaderRecordList, block: ScopeId) {
        for record in self.ctx.pools.stmts.header_records(records) {
            let text = self.ctx.pools.ident(record.name);
            if self.is_local_name(text, block) {
                continue;
            }
            let Some(table) = self.scoped_table(text) else {
                continue;
            };
            match record.strength {
                HeaderStrength::Strong => self.records_in_scope().enter_strong(table),
                HeaderStrength::Preselect => self.records_in_scope().open(table),
            }
        }
    }

    /// Whether a record in scope at `scope` has a table that is not known, so
    /// any name could be a field of it. A temp-table that is `LIKE` such a one
    /// has it in scope too.
    fn under_not_known_record(&self, scope: ScopeId) -> bool {
        if self.in_unread_record {
            return true;
        }
        if !self.symbols.has_not_known() {
            return false;
        }
        self.tree.ancestors(scope).any(|sid| {
            let buffers = self.tree.get(sid).bindings.get(NamespaceId::Buffers);
            buffers
                .into_iter()
                .flat_map(BindingMap::iter)
                .any(|(_, buffer)| self.symbols.is_not_known(buffer))
        })
    }

    fn temp_table_field(&self, tt: SymbolId, name: &str, depth: u8) -> Option<FieldHit> {
        if let Some(fields) = self.symbols.temp_table_fields(tt)
            && let Some(folded) = self.fid_of_text(name)
            && let Some(sym) = self.tree.get(fields).get_in(NamespaceId::Values, folded)
        {
            return Some(FieldHit::Declared(sym));
        }
        // A `LIKE` chain is short; the bound only guards a malformed cycle.
        if depth > 8 {
            return None;
        }
        match self.symbols.temp_table_like(tt)? {
            RecordSource::TempTable(like) => self.temp_table_field(like, name, depth + 1),
            RecordSource::Schema(tid) => {
                let f = self
                    .ctx
                    .schema
                    .get_by_id(tid)?
                    .get_field(&fold_atom(name))?;
                Some(FieldHit::Schema(tid, ResolvedType::from_schema_field(f)))
            }
        }
    }

    /// The symbol a field hit binds to: the temp-table's own `FIELD` symbol, or
    /// the synthesized symbol for a schema field.
    fn field_hit_symbol(&mut self, hit: FieldHit, atom: &OxablAtom, id: &Identifier) -> SymbolId {
        match hit {
            FieldHit::Declared(sym) => sym,
            FieldHit::Schema(tid, ty) => self.synth_field_symbol(tid, atom, ty, id),
        }
    }

    /// The receiver of `Publish`, `Subscribe` or `Unsubscribe`. ABL names an
    /// event only there, so only there can a name or a member be an event.
    fn walk_event_receiver(&mut self, expr_id: ExprId, scope: ScopeId) {
        const NAMES: [NamespaceId; 3] = [
            NamespaceId::Values,
            NamespaceId::Buffers,
            NamespaceId::Events,
        ];
        let expr = self.ctx.pools.expr(expr_id);
        match &expr.kind {
            ExpressionKind::Identifier(id) if self.names_event(id, scope) => {
                self.note_site_as(expr.span, SiteTarget::Reference(expr.id), AccessMode::Read);
                self.resolve_expr_ident(id, expr.id, scope, &NAMES, AccessMode::Read);
            }
            ExpressionKind::MemberAccess { object, member } => {
                self.walk_receiver(*object, scope);
                self.note_site_as(
                    member.span,
                    SiteTarget::Reference(expr.id),
                    AccessMode::Read,
                );
                self.resolve_member_reference(
                    *object,
                    member,
                    expr.id,
                    &[NamespaceId::Values, NamespaceId::Events],
                    AccessMode::Read,
                );
            }
            _ => self.walk_receiver(expr_id, scope),
        }
    }

    /// Whether the class body declares or inherits an event of the name `id`.
    fn names_event(&mut self, id: &Identifier, scope: ScopeId) -> bool {
        self.fid(id).is_some_and(|folded| {
            self.tree
                .resolve(scope, NamespaceId::Events, folded)
                .is_some()
        }) || self
            .lookup_inherited_ident(id, &[NamespaceId::Events])
            .is_some()
    }

    /// Walk an expression used as a method/member *receiver*. Unresolved
    /// identifiers and field-access chains become `External` rather than
    /// `NotInScope` — package-qualified static types and dynamic handles are
    /// not local symbols (#58 items C/D).
    fn walk_receiver(&mut self, expr_id: ExprId, scope: ScopeId) {
        self.walk_receiver_link(expr_id, scope, true);
    }

    /// [`Self::walk_receiver`] for one link of a receiver chain. `whole` is
    /// whether this link is the entire receiver, and so could be a type name;
    /// the `pkg` in `pkg.Util:Two()` is only a package segment, and recording
    /// it as a class site would report a class nobody named.
    fn walk_receiver_link(&mut self, expr_id: ExprId, scope: ScopeId, whole: bool) {
        let expr = self.ctx.pools.expr(expr_id);
        match &expr.kind {
            ExpressionKind::Identifier(id) => {
                // The scope tree first, always: a locally declared name must not
                // be shadowed by a workspace class that happens to share it.
                self.walk_expression(expr_id, scope, AccessMode::Read);
                // `:name` reads an attribute of the widget in focus; it is never
                // a type name.
                let name = self.ctx.pools.ident(*id);
                if !name.starts_with(':') {
                    self.try_receiver_type(expr.id, name, scope, identifier_span(id), whole);
                }
                self.soften_unresolved_to_external(expr.id);
            }
            ExpressionKind::FieldAccess { .. } if self.walk_buffer_record(expr_id, scope) => {}
            ExpressionKind::FieldAccess { qualifier, field } => {
                // Soften each link of a package path; still attempt real
                // buffer/table field resolution first.
                self.walk_receiver_link(*qualifier, scope, false);
                self.resolve_field_access(*qualifier, field, expr.id, scope, AccessMode::Read);
                // Over the whole chain, because resolving three or more parts
                // reads the earlier links again and marks them undefined.
                self.soften_receiver_chain(expr);
                if whole {
                    self.try_dotted_receiver_type(expr, scope);
                }
            }
            // A link of a chain resolves as a member of its own receiver, so
            // the next link knows its class.
            ExpressionKind::MemberAccess { .. } | ExpressionKind::MethodCall { .. } => {
                self.walk_expression(expr_id, scope, AccessMode::Read);
            }
            ExpressionKind::ArrayAccess { array, index } => {
                self.walk_receiver_link(*array, scope, false);
                self.walk_expression(*index, scope, AccessMode::Read);
            }
            _ => {
                self.walk_expression(expr_id, scope, AccessMode::Read);
                self.soften_unresolved_to_external(expr.id);
            }
        }
    }

    /// [`Self::soften_unresolved_to_external`] for each link of a dotted chain.
    fn soften_receiver_chain(&mut self, expr: &Expression) {
        let mut link = expr;
        loop {
            self.soften_unresolved_to_external(link.id);
            let ExpressionKind::FieldAccess { qualifier, .. } = &link.kind else {
                break;
            };
            link = self.ctx.pools.expr(*qualifier);
        }
    }

    /// Field resolution can revisit earlier links. Soften the complete package
    /// path only after the receiver's final lookup has identified it.
    fn soften_package_receiver(&mut self, expr: &Expression) {
        if let ExpressionKind::FieldAccess { qualifier, .. } = &expr.kind {
            self.soften_package_receiver(self.ctx.pools.expr(*qualifier));
        }
        if let Some(Resolution::Unresolved {
            name,
            reason: UnresolvedReason::NotInScope | UnresolvedReason::NoSchema,
        }) = self.references.get(expr.id).cloned()
        {
            self.references.insert(
                expr.id,
                Resolution::Unresolved {
                    name,
                    reason: UnresolvedReason::External,
                },
            );
        }
    }

    /// Record text the parser skipped, when the context asks for navigation
    /// sites: the names in it are not sites.
    fn note_unmodelled_span(&mut self, span: Span) {
        if self.ctx.record_sites && span != Span::DUMMY {
            self.symbols
                .record_unmodelled_span(VirtualSpan::new(span.start, span.end));
        }
    }

    /// Record where a name is written, when the context asks for navigation sites.
    fn note_site(&mut self, span: Span, target: SiteTarget) {
        self.note_site_as(span, target, AccessMode::Read);
    }

    /// [`Self::note_site`] with the access the statement makes.
    ///
    /// Every resolved name comes here, and a check of a file keeps no sites, so
    /// the test is inlined and the record is not.
    #[inline(always)]
    fn note_site_as(&mut self, span: Span, target: SiteTarget, mode: AccessMode) {
        if self.track_sites {
            self.keep_site(span, target, mode);
        }
    }

    #[inline(never)]
    fn keep_site(&mut self, span: Span, target: SiteTarget, mode: AccessMode) {
        if let SiteTarget::Symbol(sym) = target {
            self.note_default_record(sym, span);
        }
        if self.ctx.record_sites {
            self.symbols.record_site(Site {
                span: VirtualSpan::new(span.start, span.end),
                target,
                write: mode != AccessMode::Read,
            });
        }
    }

    /// The sites of a field access that the walk does not reach as expressions:
    /// the field name, and each qualifier of a `db.table.field` chain.
    fn note_field_sites(
        &mut self,
        qualifier: ExprId,
        field: &Identifier,
        expr_id: NodeId,
        mode: AccessMode,
    ) {
        if !self.ctx.record_sites {
            return;
        }
        self.note_site_as(field.span, SiteTarget::Reference(expr_id), mode);
        let mut next = Some(self.ctx.pools.expr(qualifier));
        while let Some(expr) = next {
            self.note_site(name_span(expr), SiteTarget::Reference(expr.id));
            next = match &expr.kind {
                ExpressionKind::FieldAccess { qualifier, field } => {
                    self.note_site(field.span, SiteTarget::Reference(expr.id));
                    Some(self.ctx.pools.expr(*qualifier))
                }
                _ => None,
            };
        }
    }

    /// Record a class name in a type position with what it resolved to.
    fn note_type_site(&mut self, raw: &str, lookup: TypeLookup, site: VirtualSpan) {
        let name = fold_atom(raw);
        let resolution = match lookup {
            TypeLookup::Local(sym) | TypeLookup::Indexed(sym) | TypeLookup::BuiltinSure(sym) => {
                Resolution::Resolved(sym)
            }
            TypeLookup::NotFound => Resolution::Unresolved {
                name,
                reason: UnresolvedReason::AbsentFromWorkspace,
            },
            TypeLookup::Unusable => Resolution::Unresolved {
                name,
                reason: UnresolvedReason::PresentButUnusable,
            },
            TypeLookup::Unknowable => Resolution::Unresolved {
                name,
                reason: UnresolvedReason::Unknowable,
            },
            TypeLookup::Builtin(_)
            | TypeLookup::Dotnet(_)
            | TypeLookup::External
            | TypeLookup::NotLooked => Resolution::Unresolved {
                name,
                reason: UnresolvedReason::External,
            },
        };
        self.symbols.record_site(Site {
            span: site,
            target: SiteTarget::Type(resolution),
            write: false,
        });
    }

    fn soften_unresolved_to_external(&mut self, expr_id: NodeId) {
        if let Some(Resolution::Unresolved {
            name,
            reason: UnresolvedReason::NotInScope,
        }) = self.references.get(expr_id).cloned()
        {
            self.references.insert(
                expr_id,
                Resolution::Unresolved {
                    name,
                    reason: UnresolvedReason::External,
                },
            );
        }
    }

    /// With no schema loaded, a record name that nothing in scope declares may
    /// be a database table, as in `FIND` or `FOR EACH`: record the miss as
    /// `NoSchema`, not `NotInScope`.
    fn soften_record_miss_without_schema(&mut self, expr_id: NodeId) {
        if self.ctx.schema_loaded {
            return;
        }
        if let Some(Resolution::Unresolved {
            name,
            reason: UnresolvedReason::NotInScope,
        }) = self.references.get(expr_id).cloned()
        {
            self.references.insert(
                expr_id,
                Resolution::Unresolved {
                    name,
                    reason: UnresolvedReason::NoSchema,
                },
            );
        }
    }

    /// Resolve the type-name operand `raw` of a `CAST`, `TYPE-OF` or
    /// `GET-CLASS` call in the `Types` namespace, the way a `NEW` operand is, and
    /// record the answer on the operand's node.
    fn resolve_type_operand(&mut self, operand: &Expression, raw: &str, scope: ScopeId) {
        self.note_site(operand.span, SiteTarget::Reference(operand.id));
        let span = VirtualSpan::new(operand.span.start, operand.span.end);
        let lookup = self.resolve_type_name(raw, scope, span);
        self.note_class_site(raw, lookup, span);
        let atom = fold_atom(raw);
        let resolution = match lookup {
            TypeLookup::Local(sym) | TypeLookup::Indexed(sym) => {
                self.bump_count(sym, AccessMode::Read);
                Resolution::Resolved(sym)
            }
            TypeLookup::BuiltinSure(sym) => Resolution::Resolved(sym),
            TypeLookup::NotFound => Resolution::Unresolved {
                reason: self.absent_type_reason_at(raw, &atom, operand.span),
                name: atom,
            },
            TypeLookup::Unusable => Resolution::Unresolved {
                name: atom,
                reason: UnresolvedReason::PresentButUnusable,
            },
            TypeLookup::Unknowable => Resolution::Unresolved {
                name: atom,
                reason: UnresolvedReason::Unknowable,
            },
            TypeLookup::Builtin(_)
            | TypeLookup::Dotnet(_)
            | TypeLookup::External
            | TypeLookup::NotLooked => Resolution::Unresolved {
                name: atom,
                reason: UnresolvedReason::External,
            },
        };
        self.references.insert(operand.id, resolution);
    }

    /// Read an operand whose bare name may not be a variable: a static widget,
    /// frame or browse (`APPLY "CHOOSE" TO btnOk`) or a table (`CREATE BUFFER h
    /// FOR TABLE Customer`). A bare name that does not resolve is not an error;
    /// anything compound resolves as an expression.
    fn walk_lenient_operand(&mut self, e_id: ExprId, scope: ScopeId) {
        let e = self.ctx.pools.expr(e_id);
        match &e.kind {
            ExpressionKind::Identifier(id) => {
                self.resolve_statement_ident(id, scope, &[NamespaceId::Values], AccessMode::Read);
            }
            _ => self.walk_expression(e_id, scope, AccessMode::Read),
        }
    }

    /// The table that the string literal of `CREATE BUFFER ... FOR TABLE`
    /// names when the program runs, with two or more databases.
    fn note_runtime_table(&mut self, operand: ExprId) {
        let schema = self.ctx.schema;
        if !(self.ctx.schema_loaded && schema.is_multi()) {
            return;
        }
        let ExpressionKind::Literal(Literal::String(literal)) = &self.ctx.pools.expr(operand).kind
        else {
            return;
        };
        let Some((resolution, key)) = runtime_table_use(schema, self.ctx.pools.name(literal.value))
        else {
            return;
        };
        let records = self.records();
        match resolution {
            Some(resolution) => {
                records
                    .table_resolutions
                    .insert(literal.span, (resolution, key));
            }
            None => {
                records.unanswered_lookups.insert((literal.span, key));
            }
        }
    }

    /// Resolve an `Identifier` in a **statement** position (buffer name in
    /// `DELETE`, stream name in `DISPLAY STREAM`, etc.). Statement-level
    /// identifiers don't carry their own NodeId in v1, so no entry is
    /// recorded in the `references` side table — only read/write counts
    /// bump on resolution. Lint rules that need the statement-level
    /// identifier span walk the AST directly.
    fn resolve_statement_ident(
        &mut self,
        id: &Identifier,
        scope: ScopeId,
        namespaces: &[NamespaceId],
        mode: AccessMode,
    ) -> Option<SymbolId> {
        self.resolve_statement_ident_as(id, scope, namespaces, mode, mode)
    }

    /// [`Self::resolve_statement_ident`] whose navigation site carries `site`
    /// instead of `mode`: the access that the counts see and the one that the
    /// editor shows can differ (`DELETE` changes a record the lints count as read).
    fn resolve_statement_ident_as(
        &mut self,
        id: &Identifier,
        scope: ScopeId,
        namespaces: &[NamespaceId],
        mode: AccessMode,
        site: AccessMode,
    ) -> Option<SymbolId> {
        let sym = match self.lookup_statement_ident(id, scope, namespaces) {
            Some(sym) => sym,
            None => self.lookup_inherited_ident(id, namespaces)?,
        };
        self.note_site_as(id.span, SiteTarget::Symbol(sym), site);
        self.bump_count(sym, mode);
        if self.track_block_vars {
            self.note_block_var_use(sym, scope, mode);
        }
        Some(sym)
    }

    /// The inherited member a statement-position name means, tried after the
    /// scope chain like on the expression path. `None` for an inaccessible one.
    fn lookup_inherited_ident(
        &mut self,
        id: &Identifier,
        namespaces: &[NamespaceId],
    ) -> Option<SymbolId> {
        let class = self.current_class?;
        match self.lookup_inherited(class, namespaces, id) {
            InheritedLookup::Member(sym) => Some(sym),
            InheritedLookup::Inaccessible | InheritedLookup::Absent => None,
        }
    }

    /// Point the implicit buffer a `FOR EACH` declared in `block` at the table
    /// of the inherited member of the same name, which hides a schema table.
    ///
    /// The declare pass cannot see a superclass, so it linked the buffer to a
    /// schema table of that name, or to none.
    fn link_inherited_record(&mut self, owner: NodeId, id: &Identifier, block: ScopeId) {
        let Some(class) = self.current_class else {
            return;
        };
        let Some(folded) = self.fid(id) else {
            return;
        };
        // A buffer an enclosing declaration bound here is not this statement's.
        let Some(implicit) = self.tree.get(block).get_in(NamespaceId::Buffers, folded) else {
            return;
        };
        if self.symbols.get(implicit).declaration != owner {
            return;
        }
        let namespaces = [NamespaceId::Buffers, NamespaceId::Tables];
        if let InheritedLookup::Member(member) = self.lookup_inherited(class, &namespaces, id) {
            debug_assert!(
                self.lazy
                    .as_ref()
                    .is_none_or(|lazy| !lazy.bare_fields.contains_key(&block)),
                "link_inherited_record changes a buffer source after the bare-field cache of its scope was built"
            );
            self.symbols.get_mut(implicit).table_id = self.symbols.get(member).table_id;
            if self.symbols.is_not_known(member) {
                self.symbols.record_not_known(implicit);
            }
        }
    }

    /// The table resolution of a `FOR` record, which the walk reads as a
    /// buffer in scope. A `DEFINE BUFFER` of the name has none.
    fn note_for_record(&mut self, owner: NodeId, id: &Identifier, block: ScopeId) {
        let buffer = self
            .fid(id)
            .and_then(|folded| self.tree.resolve(block, NamespaceId::Buffers, folded));
        let Some(buffer) = buffer else {
            return;
        };
        let symbol = self.symbols.get(buffer);
        let own = symbol.declaration == owner;
        if !own && !symbol.flags.contains(SymbolFlags::DEFAULT_RECORD) {
            return;
        }
        let namespaces = [NamespaceId::Buffers, NamespaceId::Tables];
        if self.lookup_inherited_ident(id, &namespaces).is_some() {
            return;
        }
        let text = self.ctx.pools.ident(*id);
        let mut found = MultiTable::Absent;
        self.in_place(Place::Header(StatementForm::ForEach), |walker| {
            found = walker.multi_table(text, id.span);
        });
        // The declare pass knows no default buffer, so its table may differ.
        if own {
            if found == MultiTable::NotKnown {
                self.symbols.record_not_known(buffer);
            }
            let symbol = self.symbols.get_mut(buffer);
            symbol.table_id = match found {
                MultiTable::One(table) => Some(table),
                MultiTable::NotKnown | MultiTable::Absent => None,
            };
            symbol
                .flags
                .set(SymbolFlags::DEFAULT_RECORD, symbol.table_id.is_some());
        }
    }

    /// Resolve the fields that follow `EXCEPT` in a `DISPLAY`.
    ///
    /// `EXCEPT` belongs to the `VERB FILE` form, which names exactly one record
    /// (the compiler refuses a list of several with error 1496). So an entry is
    /// judged only when the statement has one item and that item is a record
    /// that resolved. Then a bare entry is a field of that record, or unknown
    /// (error 442). A qualified entry must name that record: its own field
    /// resolution stands when the qualifier is the displayed record, and a
    /// qualifier that is another table, a temp-table or an unknown name makes
    /// the entry unknown (error 201). With several items, or a first item that
    /// is no resolved record, an entry stays unrecorded: no finding is better
    /// than a guess about a statement the compiler refuses.
    fn walk_except_fields(&mut self, items: &[DisplayItem], except: &[ExprId], scope: ScopeId) {
        if except.is_empty() {
            return;
        }
        let record = match items {
            [item] => {
                let id = self.ctx.pools.expr(item.expression).id;
                match self.references.get(id) {
                    Some(Resolution::Resolved(sym)) if self.is_record(*sym) => Some(*sym),
                    _ => None,
                }
            }
            _ => None,
        };
        for &field in except {
            let mut inner = field;
            while let ExpressionKind::ArrayAccess { array, index } = self.ctx.pools.expr(inner).kind
            {
                self.walk_expression(index, scope, AccessMode::Read);
                inner = array;
            }
            let expr = self.ctx.pools.expr(inner);
            let ExpressionKind::Identifier(name) = &expr.kind else {
                self.walk_expression(inner, scope, AccessMode::Read);
                self.judge_qualified_except(inner, record);
                continue;
            };
            let Some(record) = record else {
                continue;
            };
            let (node, name) = (expr.id, *name);
            self.note_site_as(name.span, SiteTarget::Reference(node), AccessMode::Read);
            let resolution = self.record_field_resolution(record, &name, AccessMode::Read);
            self.references.insert(node, resolution);
        }
    }

    /// Settle the resolution of a qualified `EXCEPT` entry that the expression
    /// walk resolved against its own qualifier: it stands when the qualifier is
    /// the displayed `record`, is unknown when the qualifier is another record
    /// of the schema, and is `External` (no rule reports it) in every case the
    /// compiler's answer is not certain.
    fn judge_qualified_except(&mut self, entry: ExprId, record: Option<SymbolId>) {
        let expr = self.ctx.pools.expr(entry);
        let ExpressionKind::FieldAccess { qualifier, field } = &expr.kind else {
            return;
        };
        let (node, field) = (expr.id, *field);
        let qualifier = self.ctx.pools.expr(*qualifier);
        let reason = match (record, &qualifier.kind) {
            (Some(record), ExpressionKind::Identifier(_)) if self.ctx.schema_loaded => {
                let displayed = self.symbols.get(record).table_id;
                match self.references.get(qualifier.id) {
                    Some(Resolution::Resolved(q)) if *q == record => return,
                    Some(Resolution::Resolved(q)) if self.is_record(*q) => {
                        let other = self.symbols.get(*q).table_id;
                        if displayed.is_some() && displayed != other {
                            UnresolvedReason::NotInScope
                        } else {
                            UnresolvedReason::External
                        }
                    }
                    Some(Resolution::Unresolved {
                        reason: UnresolvedReason::NotInScope,
                        ..
                    }) if displayed.is_some() => UnresolvedReason::NotInScope,
                    _ => UnresolvedReason::External,
                }
            }
            _ => UnresolvedReason::External,
        };
        let name = self.atom_of(&field);
        self.references
            .insert(node, Resolution::Unresolved { name, reason });
    }

    /// Whether `sym` is a buffer or a table: a symbol that has fields.
    fn is_record(&self, sym: SymbolId) -> bool {
        matches!(
            self.symbols.get(sym).kind,
            SymbolKind::Buffer | SymbolKind::TempTable
        )
    }

    /// Resolve a name the statement uses as a record: `FIND`, `CREATE`,
    /// `DELETE`, `BUFFER-COPY` and the other forms that name a buffer and
    /// nothing else.
    ///
    /// A local buffer or temp-table wins. Otherwise a schema table binds its
    /// default buffer, as the same name does in an expression, so the file
    /// depends on the table even when it never names one of its fields.
    fn resolve_record_ident(
        &mut self,
        id: &Identifier,
        scope: ScopeId,
        namespaces: &[NamespaceId],
        mode: AccessMode,
    ) {
        self.resolve_record_ident_as(id, scope, namespaces, mode, mode);
    }

    /// [`Self::resolve_record_ident`] with the access of the navigation site apart.
    fn resolve_record_ident_as(
        &mut self,
        id: &Identifier,
        scope: ScopeId,
        namespaces: &[NamespaceId],
        mode: AccessMode,
        site: AccessMode,
    ) {
        if self
            .resolve_statement_ident_as(id, scope, namespaces, mode, site)
            .is_none()
            && let Some(sym) = self.schema_default_buffer_as(id, site)
        {
            self.bump_count(sym, mode);
            if let Some(table) = self.symbols.get(sym).table_id {
                self.open_record(table);
            }
        }
    }

    /// The synthesized default buffer of the schema table `id` names, or `None`
    /// when no schema is loaded or it names no table.
    ///
    /// The caller has already found no local buffer or table of that name.
    fn schema_default_buffer(&mut self, id: &Identifier) -> Option<SymbolId> {
        self.schema_default_buffer_as(id, AccessMode::Read)
    }

    /// [`Self::schema_default_buffer`] with the access of the statement that names it.
    fn schema_default_buffer_as(&mut self, id: &Identifier, mode: AccessMode) -> Option<SymbolId> {
        self.schema_default_buffer_named(self.ctx.pools.ident(*id), id.span, mode)
    }

    fn schema_default_buffer_named(
        &mut self,
        raw: &str,
        span: Span,
        mode: AccessMode,
    ) -> Option<SymbolId> {
        let (sym, table) = self.bind_schema_default_buffer(raw, span, mode)?;
        self.note_written_table(table, span);
        Some(sym)
    }

    /// [`Self::schema_default_buffer_named`] for a name that is not certain to
    /// be the table, so it is no use of it.
    fn bind_schema_default_buffer(
        &mut self,
        raw: &str,
        span: Span,
        mode: AccessMode,
    ) -> Option<(SymbolId, TableId)> {
        if !self.ctx.schema_loaded {
            return None;
        }
        let schema = self.ctx.schema;
        let (tid, atom) = if schema.is_multi() {
            (self.record_table(raw, span)?, fold_atom(raw))
        } else {
            [Some(raw), strip_db_qualifier(raw)]
                .into_iter()
                .flatten()
                .map(fold_atom)
                .find_map(|atom| Some((schema.resolve_table(&atom)?, atom)))?
        };
        let sym =
            self.synth_table_buffer_symbol_at(tid, &atom, VirtualSpan::new(span.start, span.end));
        self.note_site_as(span, SiteTarget::Symbol(sym), mode);
        Some((sym, tid))
    }

    /// The schema table that `written` names, kept as a use of it.
    fn note_schema_table_name(&mut self, written: &str, span: Span) -> Option<TableId> {
        if !self.ctx.schema_loaded {
            return None;
        }
        let schema = self.ctx.schema;
        let table = if schema.is_multi() {
            self.record_table(written, span)?
        } else {
            [Some(written), strip_db_qualifier(written)]
                .into_iter()
                .flatten()
                .find_map(|name| schema.resolve_table(&fold_atom(name)))?
        };
        self.note_written_table(table, span);
        Some(table)
    }

    /// Keep the name at `span` as a use of `table`, cut to the table part.
    fn note_written_table(&mut self, table: TableId, span: Span) {
        let text = self.ctx.source.get(span.start as usize..span.end as usize);
        let qualifier = text.and_then(|t| t.rfind('.')).map_or(0, |at| at + 1);
        self.note_lookup(SemanticLookup {
            span: Span {
                start: span.start + byte_count(qualifier),
                end: span.end,
            },
            table,
            named: Named::Table,
        });
    }

    /// Keep the name at `span` as a use of the table when it names the buffer
    /// that a `FOR` statement declared for it.
    #[inline(always)]
    fn note_default_record(&mut self, sym: SymbolId, span: Span) {
        if self.track_default_records {
            self.note_default_record_use(sym, span);
        }
    }

    #[inline]
    fn note_default_record_use(&mut self, sym: SymbolId, span: Span) {
        let symbol = self.symbols.get(sym);
        if symbol.flags.contains(SymbolFlags::DEFAULT_RECORD)
            && let Some(table) = symbol.table_id
        {
            self.note_written_table(table, span);
            if self.ctx.schema.is_multi() {
                self.note_trigger_buffer(span);
            }
        }
    }

    /// A trigger inside the block has buffers of its own.
    #[inline(never)]
    fn note_trigger_buffer(&mut self, span: Span) {
        if self.driver().is_some_and(|driver| driver.in_trigger())
            && let Some(written) = self.ctx.source.get(span.start as usize..span.end as usize)
        {
            self.multi_table(written, span);
        }
    }

    #[inline]
    fn note_lookup(&mut self, lookup: SemanticLookup) {
        let lazy = self.lazy.get_or_insert_with(Default::default);
        lazy.records.lookups.push(lookup);
    }

    fn note_written_field(&mut self, table: TableId, name: &str, span: Span) {
        if let Some(position) = self.schema_field(table, name, false) {
            self.note_lookup(SemanticLookup {
                span,
                table,
                named: Named::Field(position),
            });
        }
    }

    /// Note the temp-table, buffer or (with `schema`) schema table that a
    /// declaration names (`TABLE FOR tt`, `DEFINE DATASET ds FOR tt`), for
    /// navigation. No read is credited.
    fn note_named_table(&mut self, id: &Identifier, scope: ScopeId, schema: bool) {
        if !self.ctx.record_sites && !schema {
            return;
        }
        match self.lookup_statement_ident(id, scope, &[NamespaceId::Buffers, NamespaceId::Tables]) {
            Some(sym) => self.note_site(id.span, SiteTarget::Symbol(sym)),
            None if schema && self.ctx.record_sites => {
                self.schema_default_buffer(id);
            }
            None if schema => {
                self.note_schema_table_name(self.ctx.pools.ident(*id), id.span);
            }
            None => {}
        }
    }

    /// Note the dataset that `DATASET FOR ds` names. The parameter takes the
    /// name in the same scope, so the search starts past the parameters.
    fn note_named_dataset(&mut self, id: &Identifier, scope: ScopeId) {
        if !self.ctx.record_sites {
            return;
        }
        let Some(name) = self.fid(id) else {
            return;
        };
        let dataset = self.tree.ancestors(scope).find_map(|at| {
            let sym = self.tree.get(at).get_in(NamespaceId::Values, name)?;
            (self.symbols.get(sym).kind == SymbolKind::Dataset).then_some(sym)
        });
        if let Some(sym) = dataset {
            self.note_site(id.span, SiteTarget::Symbol(sym));
        }
    }

    /// Note the table a declaration copies with `LIKE`: the table of
    /// `LIKE table.field` or `LIKE db.table.field`, or the table itself when
    /// `whole_table` (`DEFINE TEMP-TABLE tt LIKE table`).
    ///
    /// No read is credited: the declaration takes the table's shape and does
    /// not touch a record. A bare `LIKE field` names no table, and a qualifier
    /// that is a local buffer or temp-table is that symbol's own dependency.
    fn note_like_source(&mut self, source: &Identifier, scope: ScopeId, whole_table: bool) {
        let pools = self.ctx.pools;
        self.note_named_record(pools.ident(*source), source.span, scope, whole_table);
    }

    /// [`Self::note_like_source`] for the name `written` at `source`.
    fn note_named_record(
        &mut self,
        written: &str,
        source: Span,
        scope: ScopeId,
        whole_table: bool,
    ) {
        if !whole_table
            && self.ctx.schema_loaded
            && self.ctx.schema.is_multi()
            && self.like_field_position(written, source, scope)
        {
            return;
        }
        let (table_name, table_span) = if whole_table {
            (written, source)
        } else {
            let Some((qualifier, _field)) = written.rsplit_once('.') else {
                return;
            };
            (
                qualifier,
                Span {
                    start: source.start,
                    end: source.start + byte_count(qualifier.len()),
                },
            )
        };
        let local = self
            .lookup_name(
                table_name,
                scope,
                &[NamespaceId::Buffers, NamespaceId::Tables],
            )
            // `DEFINE TEMP-TABLE ... LIKE` reads a table, see `like_source_of`.
            .filter(|&sym| {
                !(whole_table
                    && self.ctx.schema.is_multi()
                    && self.symbols.get(sym).kind == SymbolKind::Buffer)
            });
        let record = match local {
            Some(sym) => {
                self.note_site(table_span, SiteTarget::Symbol(sym));
                Some(sym)
            }
            None => self.schema_default_buffer_named(table_name, table_span, AccessMode::Read),
        };
        if !whole_table
            && let Some(record) = record
            && let Some(field) = written.get(table_name.len() + 1..)
        {
            let span = Span {
                start: table_span.end + 1,
                end: source.end,
            };
            self.note_like_field(record, field, span);
        }
    }

    /// Record the field of `LIKE record.field`, for navigation and for the
    /// uses of the field: the declaration copies it, so no reference names it.
    fn note_like_field(&mut self, record: SymbolId, name: &str, span: Span) {
        let target = match self.symbols.record_source(record) {
            Some(RecordSource::Schema(tid)) => SiteTarget::SchemaField(tid),
            Some(RecordSource::TempTable(tt)) => match self.temp_table_field(tt, name, 0) {
                Some(FieldHit::Declared(sym)) => SiteTarget::Symbol(sym),
                Some(FieldHit::Schema(tid, _)) => SiteTarget::SchemaField(tid),
                None => return,
            },
            None => return,
        };
        if let SiteTarget::SchemaField(table) = target {
            self.note_written_field(table, name, span);
        }
        self.note_site(span, target);
    }

    /// Note the tables the `LIKE` frame fields copy.
    fn note_frame_field_sources(&mut self, fields: &[FrameField], scope: ScopeId) {
        for field in fields {
            if let TypeSource::Like { source } = &field.type_source {
                self.note_like_source(source, scope, false);
            }
        }
    }

    /// Note the schema fields that the indexes of the `LIKE` temp-table `name`
    /// list: the temp-table copies them, so no reference names them.
    fn note_index_fields(&mut self, name: &Identifier, indexes: &[TempTableIndex], scope: ScopeId) {
        let pools = self.ctx.pools;
        let records = [NamespaceId::Buffers, NamespaceId::Tables];
        let Some(RecordSource::TempTable(temp_table)) = self
            .lookup_name(pools.ident(*name), scope, &records)
            .and_then(|record| self.symbols.record_source(record))
        else {
            return;
        };
        for field in indexes.iter().flat_map(|index| &index.fields) {
            let written = pools.ident(field.name);
            if let Some(FieldHit::Schema(table, _)) = self.temp_table_field(temp_table, written, 0)
            {
                self.note_written_field(table, written, field.name.span);
            }
        }
    }

    /// Note each `table.field` of the statement at `span`. The effects walk
    /// reads a `FORM` as a declaration and passes over a `REPOSITION`, so
    /// neither gives the field a use.
    fn note_statement_fields(&mut self, span: Span, scope: ScopeId) {
        use oxabl_lexer::Kind;
        if !self.ctx.schema_loaded {
            return;
        }
        let source = self.ctx.source;
        let Some(text) = source.get(span.start as usize..span.end as usize) else {
            return;
        };
        let mut tokens = oxabl_lexer::Lexer::new(text)
            .filter(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
            .peekable();
        while tokens.peek().is_some() {
            let Some(name) = next_name(&mut tokens, text) else {
                tokens.next();
                continue;
            };
            let Some((table, field)) = text[name.clone()].rsplit_once('.') else {
                continue;
            };
            if let Some(record) = self.record_named(table, scope) {
                let end = span.start + byte_count(name.end);
                let field_span = Span {
                    start: end - byte_count(field.len()),
                    end,
                };
                self.note_field_of(record, field, field_span);
            }
        }
    }

    /// Note `table.field` where a trigger names it. The parser keeps only a
    /// part of the name (the record of `ON LEAVE OF t.f`, `db.table` of
    /// `ON ASSIGN OF db.table.f`), so the whole of it is read from the text.
    fn note_trigger_field(&mut self, named: &Identifier, scope: ScopeId) {
        use oxabl_lexer::Kind;
        if !self.ctx.schema_loaded {
            return;
        }
        let Some(rest) = self.ctx.source.get(named.span.start as usize..) else {
            return;
        };
        // A name holds no white space, so the lexer needs no more than this.
        let text = &rest[..rest.find(char::is_whitespace).unwrap_or(rest.len())];
        let mut tokens = oxabl_lexer::Lexer::new(text)
            .filter(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
            .peekable();
        let Some(range) = next_name(&mut tokens, text) else {
            return;
        };
        let span = Span {
            start: named.span.start,
            end: named.span.start + byte_count(range.end),
        };
        self.note_named_record(&text[range], span, scope, false);
    }

    /// Note a field that a declaration lists for the record `buffer`: the
    /// effects walk gives it no use. A local temp-table of the name wins.
    fn note_listed_field(&mut self, buffer: &Identifier, field: &Identifier, scope: ScopeId) {
        if !self.ctx.schema_loaded {
            return;
        }
        let pools = self.ctx.pools;
        let written = pools.ident(*buffer);
        let records = [NamespaceId::Buffers, NamespaceId::Tables];
        let table = match self.lookup_name(written, scope, &records) {
            Some(record) => match self.symbols.record_source(record) {
                Some(RecordSource::Schema(table)) => Some(table),
                _ => None,
            },
            None => self.record_table(written, buffer.span),
        };
        let Some(table) = table else {
            return;
        };
        // The list can write `record.field`.
        let name = pools.ident(*field);
        let start = name.rfind('.').map_or(0, |dot| dot + 1);
        let span = Span {
            start: field.span.start + byte_count(start),
            end: field.span.end,
        };
        self.note_written_field(table, &name[start..], span);
    }

    fn note_relation_fields(
        &mut self,
        relations: &[DataRelation],
        parent_ids: &[ParentIdRelation],
        scope: ScopeId,
    ) {
        for relation in relations {
            for (parent, child) in &relation.relation_fields {
                self.note_listed_field(&relation.parent_buffer, parent, scope);
                self.note_listed_field(&relation.child_buffer, child, scope);
            }
        }
        for relation in parent_ids {
            self.note_listed_field(&relation.child_buffer, &relation.id_field, scope);
            let fields = relation
                .parent_fields_before
                .iter()
                .chain(&relation.parent_fields_after);
            for field in fields {
                self.note_listed_field(&relation.parent_buffer, field, scope);
            }
        }
    }

    /// Note the table a database trigger names: `ON WRITE OF table`, or the
    /// table of `ON ASSIGN OF table.field`.
    fn note_trigger_table(&mut self, event: DbTriggerEvent, target: &Identifier, scope: ScopeId) {
        let namespaces = [NamespaceId::Buffers, NamespaceId::Tables];
        if self
            .lookup_statement_ident(target, scope, &namespaces)
            .is_some()
        {
            return;
        }
        // `ASSIGN OF table.field`: the last part must not be read as a table.
        if event == DbTriggerEvent::Assign {
            self.note_trigger_field(target, scope);
        } else if self.schema_default_buffer(target).is_none() {
            self.note_like_source(target, scope, false);
        }
    }

    /// Whether the table names that only a word of the text gives are read.
    /// One database reads them; with more, the operands of a statement are read
    /// from its tokens instead.
    fn reads_table_words(&self) -> bool {
        self.ctx.schema_loaded && !self.ctx.schema.is_multi()
    }

    /// [`Self::note_unmodelled_schema_tables`] over the names in source text
    /// the parser passed over. See [`unmodelled_names`].
    fn note_unmodelled_text(&mut self, span: Span, scope: ScopeId) {
        if !self.reads_table_words() {
            return;
        }
        for (name, name_span) in unmodelled_names(self.ctx.source, span) {
            self.note_unmodelled_schema_table(name, name_span, scope);
        }
    }

    /// [`Self::note_unmodelled_text`] for the rest of a `FOR EACH` header,
    /// whose joins name records that may be `db.table`.
    fn note_record_text(&mut self, span: Span, scope: ScopeId) {
        if !self.reads_table_words() {
            return;
        }
        let Some(text) = self.ctx.source.get(span.start as usize..span.end as usize) else {
            return;
        };
        if opens_with_end(text) {
            return;
        }
        let tokens = oxabl_lexer::Lexer::new(text).peekable();
        let records = RecordNames::Qualified(None);
        for (name, name_span) in header_names(tokens, text, span.start, records) {
            self.note_unmodelled_schema_table(name, name_span, scope);
        }
    }

    /// The records of `DO FOR`, `DO PRESELECT`, `REPEAT FOR` and
    /// `REPEAT PRESELECT`, which are not in the AST. Only a block whose
    /// keyword is followed by `FOR` or `PRESELECT` is lexed past that token.
    fn note_block_records(&mut self, span: Span, scope: ScopeId) {
        use oxabl_lexer::Kind;
        if !self.reads_table_words() {
            return;
        }
        let Some(text) = self.ctx.source.get(span.start as usize..span.end as usize) else {
            return;
        };
        let mut tokens = oxabl_lexer::Lexer::new(text).peekable();
        tokens.next(); // DO or REPEAT
        tokens.next_if(|t| t.kind == Kind::Transaction);
        let Some(opener) = tokens.next_if(|t| matches!(t.kind, Kind::KwFor | Kind::Preselect))
        else {
            return;
        };
        if opener.kind == Kind::KwFor {
            self.note_strong_buffers(tokens, text, span.start, scope);
            return;
        }
        let records = RecordNames::Qualified(Some(Kind::Preselect));
        for (name, name_span) in header_names(tokens, text, span.start, records) {
            self.note_unmodelled_schema_table(name, name_span, scope);
        }
    }

    /// The buffers of `FOR b1, b2` in a `DO` or `REPEAT` header, each a record
    /// and nothing else.
    fn note_strong_buffers(
        &mut self,
        mut tokens: std::iter::Peekable<oxabl_lexer::Lexer<'_>>,
        text: &str,
        base: u32,
        scope: ScopeId,
    ) {
        while let Some(name) = next_name(&mut tokens, text) {
            let span = Span {
                start: base + byte_count(name.start),
                end: base + byte_count(name.end),
            };
            let written = &text[name];
            let records = [NamespaceId::Buffers, NamespaceId::Tables];
            match self.lookup_name(written, scope, &records) {
                Some(sym) => self.note_default_record(sym, span),
                None => {
                    self.schema_default_buffer_named(written, span, AccessMode::Read);
                }
            }
            if tokens
                .next_if(|t| t.kind == oxabl_lexer::Kind::Comma)
                .is_none()
            {
                break;
            }
        }
    }

    /// Bind every harvested name of an unmodelled statement that is a schema
    /// table and nothing local to its default buffer.
    ///
    /// The harvest keeps the qualifier of `table.field`, so this sees both a
    /// record (`UPDATE customer`) and a field (`PUT customer.name`). No read
    /// is credited: the statement is not modelled, so neither is its access.
    fn note_unmodelled_schema_tables(&mut self, names: &[Identifier], scope: ScopeId) {
        if !self.reads_table_words() {
            return;
        }
        for id in names {
            self.note_unmodelled_schema_table(self.ctx.pools.ident(*id), id.span, scope);
        }
    }

    /// [`Self::note_unmodelled_schema_tables`] for a statement whose records
    /// [`Self::note_skipped_records`] read: the other names are no use.
    fn note_unmodelled_schema_buffers(&mut self, names: &[Identifier], scope: ScopeId) {
        if !self.reads_table_words() {
            return;
        }
        for id in names {
            let name = self.ctx.pools.ident(*id);
            if !self.is_local_name(name, scope)
                && let Some((_, table)) =
                    self.bind_schema_default_buffer(name, id.span, AccessMode::Read)
            {
                self.open_record(table);
            }
        }
    }

    fn is_local_name(&self, name: &str, scope: ScopeId) -> bool {
        let namespaces = [
            NamespaceId::Values,
            NamespaceId::Buffers,
            NamespaceId::Tables,
        ];
        self.lookup_name(name, scope, &namespaces).is_some()
    }

    fn note_unmodelled_schema_table(&mut self, name: &str, span: Span, scope: ScopeId) {
        if !self.is_local_name(name, scope)
            && let Some((_, table)) = self.bind_schema_default_buffer(name, span, AccessMode::Read)
        {
            self.open_record(table);
        }
        self.note_skipped_table(name, span, scope);
    }

    /// Keep a table that a word of skipped text names: the whole name of a
    /// table, or the part before or after the `.` of `table.field` and
    /// `db.table`. An abbreviation that stands alone is too often the name of
    /// a widget or a label to say that the text uses the table.
    fn note_skipped_table(&mut self, name: &str, span: Span, scope: ScopeId) {
        let schema = self.ctx.schema;
        if !self.reads_table_words()
            || self.is_local_name(name, scope)
            || follows_object_keyword(self.ctx.source, span)
        {
            return;
        }
        let after = self.ctx.source.get(span.end as usize..).unwrap_or_default();
        let next = after
            .strip_prefix('.')
            .map(leading_name)
            .unwrap_or_default();
        let table = if next.is_empty() {
            schema.table_id(&fold_atom(name))
        } else {
            schema
                .resolve_table(&fold_atom(name))
                .or_else(|| schema.table_id(&fold_atom(next)))
        };
        if let Some(table) = table {
            self.note_lookup(SemanticLookup {
                span,
                table,
                named: Named::SkippedTable,
            });
        }
    }

    /// The records of the skipped statements whose grammar puts them at a known
    /// place: `DEFINE QUERY`, `OPEN QUERY` and `INSERT`. Returns whether the
    /// statement can use no other table. Two or more databases read the uses
    /// elsewhere, and only the records of a query are kept here.
    fn note_skipped_records(&mut self, span: Span, scope: ScopeId) -> bool {
        use oxabl_lexer::Kind;
        if !self.ctx.schema_loaded {
            return false;
        }
        let multi = self.ctx.schema.is_multi();
        let source = self.ctx.source;
        let Some(text) = source.get(span.start as usize..span.end as usize) else {
            return false;
        };
        let mut tokens = oxabl_lexer::Lexer::new(text)
            .filter(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
            .peekable();
        match tokens.next().map(|t| t.kind) {
            // The effects read the records of `OPEN QUERY`.
            Some(Kind::Open) if !multi => tokens.next().is_some_and(|t| t.kind == Kind::Query),
            Some(Kind::Insert) if !multi => {
                tokens.next_if(|t| t.kind == Kind::Into);
                let Some(record) = next_name(&mut tokens, text) else {
                    return false;
                };
                self.note_record_name(text, record, span.start, scope);
                true
            }
            Some(Kind::Define) => {
                // `QUERY` follows at most the sharing and access modifiers.
                if !tokens.by_ref().take(5).any(|t| t.kind == Kind::Query) {
                    return false;
                }
                let Some(query) = next_name(&mut tokens, text) else {
                    return false;
                };
                let query = fold_atom(&text[query]);
                if tokens.next_if(|t| t.kind == Kind::KwFor).is_none() {
                    return false;
                }
                // A query with no certain record still has its own records.
                if multi {
                    let lazy = self.lazy.get_or_insert_with(Default::default);
                    lazy.queries.entry(query.clone()).or_default();
                }
                while let Some(record) = next_name(&mut tokens, text) {
                    if let Some(source) = self.record_named(&text[record.clone()], scope) {
                        let lazy = self.lazy.get_or_insert_with(Default::default);
                        lazy.queries.entry(query.clone()).or_default().push(source);
                    }
                    let table = (!multi)
                        .then(|| self.note_record_name(text, record, span.start, scope))
                        .flatten();
                    let mut depth = 0u32;
                    for token in tokens.by_ref() {
                        match token.kind {
                            Kind::LeftParen => depth += 1,
                            Kind::RightParen => depth = depth.saturating_sub(1),
                            Kind::Comma if depth == 0 => break,
                            // `FIELDS (...)` and `EXCEPT (...)` name fields.
                            Kind::Identifier if depth > 0 => {
                                if let Some(table) = table {
                                    let field = Span {
                                        start: span.start + token.start,
                                        end: span.start + token.end,
                                    };
                                    self.note_written_field(table, token.slice(text), field);
                                }
                            }
                            _ => {}
                        }
                    }
                }
                !multi
            }
            _ => false,
        }
    }

    /// Keep the record at `name`, a range of `text`, when no local buffer or
    /// temp-table answers it.
    fn note_record_name(
        &mut self,
        text: &str,
        name: std::ops::Range<usize>,
        base: u32,
        scope: ScopeId,
    ) -> Option<TableId> {
        let span = Span {
            start: base + byte_count(name.start),
            end: base + byte_count(name.end),
        };
        let written = text.get(name)?;
        let records = [NamespaceId::Buffers, NamespaceId::Tables];
        if let Some(sym) = self.lookup_name(written, scope, &records) {
            self.note_default_record(sym, span);
            return None;
        }
        let table = self.note_schema_table_name(written, span);
        if let Some(table) = table {
            self.open_record(table);
        }
        table
    }

    /// The namespace lookup half of [`Self::resolve_statement_ident`], with no
    /// side effects at all: no count bump, no block-var note, and — critically —
    /// no write to the `references` side table.
    ///
    /// That last property is what makes it safe for the best-effort harvest in
    /// [`Self::credit_unmodelled_names`]. Contrast `resolve_expr_ident` and
    /// `resolve_field_access`, which both record `Resolution::Unresolved` on a
    /// miss and thereby feed LINT0001 / LINT0003.
    fn lookup_statement_ident(
        &self,
        id: &Identifier,
        scope: ScopeId,
        namespaces: &[NamespaceId],
    ) -> Option<SymbolId> {
        self.fid(id)
            .and_then(|name| {
                namespaces
                    .iter()
                    .find_map(|&ns| self.tree.resolve(scope, ns, name))
            })
            .or_else(|| {
                let record = namespaces.contains(&NamespaceId::Buffers);
                let written = record.then(|| self.ctx.pools.ident(*id))?;
                let declared = (self.tree, &*self.symbols);
                qualified_record(self.ctx.schema, declared, written, scope)
            })
    }

    fn lookup_name(
        &self,
        name: &str,
        scope: ScopeId,
        namespaces: &[NamespaceId],
    ) -> Option<SymbolId> {
        let name = self.fid_of_text(name)?;
        namespaces
            .iter()
            .find_map(|&ns| self.tree.resolve(scope, ns, name))
    }

    /// Best-effort-credit the names harvested from a recognized-but-unmodelled
    /// statement ([`StatementKind::Skipped`]).
    ///
    /// Only [`NamespaceId::Values`] is consulted: the three count-gated rules
    /// restrict themselves to `Variable` and `Parameter` symbols, so a flag set
    /// on a field, buffer or table could never suppress anything, and each extra
    /// namespace would cost a full scope-chain walk per harvested miss on a path
    /// that is already the expensive half of this feature.
    ///
    /// A name that resolves to nothing is dropped in silence — no diagnostic, no
    /// `references` entry. Over-crediting can only lose a diagnostic; it can
    /// never invent one.
    fn credit_unmodelled_names(&mut self, names: &[Identifier], scope: ScopeId) {
        for id in names {
            if let Some(sym) = self.lookup_statement_ident(id, scope, &[NamespaceId::Values]) {
                self.unmodelled_touch.insert(sym);
            }
        }
    }

    /// The table half of the same harvest, for a `Skipped` node the parser marked
    /// as naming a table (`DEFINE QUERY`, `OPEN QUERY`, `EMPTY TEMP-TABLE` — #130).
    ///
    /// Runs *in addition to* [`Self::credit_unmodelled_names`], never instead of
    /// it: a token can resolve in both namespaces when the program shadows names,
    /// and the two sides record different facts. The value side records that the
    /// symbol's counts cannot be judged; this side records a real read, because
    /// every form carrying the marker reads its table in every spelling its
    /// grammar admits.
    ///
    /// [`Self::resolve_statement_ident`] rather than hand-mutating the symbol: it
    /// owns folded lookup, count bumping, and block-use bookkeeping, and it stays
    /// silent on a miss — which the deliberately over-inclusive harvest requires,
    /// since most candidates in a query statement are not tables at all.
    fn credit_unmodelled_table_names(&mut self, names: &[Identifier], scope: ScopeId) {
        for id in names {
            self.resolve_statement_ident(
                id,
                scope,
                &[NamespaceId::Buffers, NamespaceId::Tables],
                AccessMode::Read,
            );
        }
    }

    /// Offer the class-shaped runs of a recognized-but-unmodelled statement, or of
    /// a modelled statement's skipped tail, to the class lookup: `NEW name(...)`
    /// and a `name:` member access. The skipped text has no expressions to walk,
    /// so without this a class it names would give neither an edge nor a row.
    ///
    /// A run that is a class is recorded like any other naming site. One that
    /// cannot be told from a handle or a table field is recorded as unattributed,
    /// so the edge set reports itself degraded rather than silent.
    fn note_unmodelled_class_runs(&mut self, span: Span, scope: ScopeId) {
        if !self.ctx.index_loaded {
            return;
        }
        let source = self.ctx.source;
        let Some(text) = source.get(span.start as usize..span.end as usize) else {
            return;
        };
        let bytes = text.as_bytes();
        if !bytes.contains(&b':') && !bytes.windows(3).any(|w| w.eq_ignore_ascii_case(b"new")) {
            return;
        }
        for run in class_shaped_runs(text) {
            let name = &text[run.name.clone()];
            let site = VirtualSpan::new(
                span.start + run.name.start as u32,
                span.start + run.name.end as u32,
            );
            if run.is_constructor {
                self.note_class_name(name, scope, site);
                continue;
            }
            // A variable, buffer or table is not a type, and neither is a chain
            // whose first segment is one.
            let first = fold_atom(name.split('.').next().unwrap_or_default());
            if [
                NamespaceId::Buffers,
                NamespaceId::Tables,
                NamespaceId::Values,
            ]
            .iter()
            .any(|ns| self.tree.resolve_name(scope, *ns, &first).is_some())
            {
                continue;
            }
            match self.resolve_type_name(name, scope, site) {
                lookup @ (TypeLookup::Indexed(_) | TypeLookup::Unusable) => {
                    self.note_class_site(name, lookup, site)
                }
                TypeLookup::Local(_)
                | TypeLookup::Builtin(_)
                | TypeLookup::BuiltinSure(_)
                | TypeLookup::Dotnet(_)
                | TypeLookup::External => {}
                TypeLookup::NotFound if self.receiver_is_no_class(name, scope) => {}
                TypeLookup::NotFound | TypeLookup::Unknowable | TypeLookup::NotLooked => {
                    self.symbols.record_unattributed_unmodelled_use(site)
                }
            }
        }
    }

    /// [`Self::credit_target_of`], and the link that the default buffers give.
    fn credit_buffer_target(&mut self, buffer: &Identifier, target: &Identifier, scope: ScopeId) {
        self.credit_target_of(buffer, target, scope);
        if self.ctx.schema.is_multi() {
            self.link_buffer_to_bound_table(buffer, target, scope);
        }
    }

    /// Point the buffer at the table that its `FOR` name means here. The
    /// declare pass knows no default buffer.
    fn link_buffer_to_bound_table(
        &mut self,
        buffer: &Identifier,
        target: &Identifier,
        scope: ScopeId,
    ) {
        let resolved = self
            .lazy
            .as_ref()
            .and_then(|lazy| lazy.records.databases().table_resolutions.get(&target.span));
        // A name that a buffer or temp-table in scope answers has none.
        let table = match resolved {
            Some((TableResolution::One(table), _)) => Some(*table),
            Some(_) => None,
            None => return,
        };
        let symbol = self
            .fid(buffer)
            .and_then(|folded| self.tree.resolve(scope, NamespaceId::Buffers, folded));
        if let Some(symbol) = symbol
            && self.symbols.get(symbol).name_span == identifier_span(buffer)
        {
            self.symbols.get_mut(symbol).table_id = table;
            if table.is_none() {
                self.symbols.record_not_known(symbol);
            }
        }
    }

    /// Point the `LIKE` of a temp-table at the table that its name means
    /// here. The declare pass knows no default buffer.
    fn link_temp_table_to_bound_table(
        &mut self,
        temp_table: &Identifier,
        like: &Identifier,
        scope: ScopeId,
    ) {
        let resolved = self
            .lazy
            .as_ref()
            .and_then(|lazy| lazy.records.databases().table_resolutions.get(&like.span));
        // A name that a temp-table in scope answers has none.
        let table = match resolved {
            Some((TableResolution::One(table), _)) => Some(*table),
            Some(_) => None,
            None => return,
        };
        let symbol = self
            .fid(temp_table)
            .and_then(|folded| self.tree.resolve(scope, NamespaceId::Buffers, folded));
        if let Some(symbol) = symbol
            && self.symbols.get(symbol).name_span == identifier_span(temp_table)
        {
            self.symbols.relink_temp_table(symbol, table);
        }
    }

    /// Credit one read on the table or temp-table a buffer definition names
    /// (#130): `DEFINE BUFFER b FOR tt.` and `DEFINE PARAMETER BUFFER b FOR tt.`
    ///
    /// The guard is load-bearing. `DEFINE BUFFER Customer FOR Customer.` is the
    /// standard ABL block-scoping idiom, and by the time the use-walk runs, the
    /// declare pass has already bound the new buffer under that same folded name
    /// in the very namespace this lookup searches first. Without the guard the
    /// target resolves to the buffer being declared and credits it a read for
    /// existing — which would silence every count-gated rule for that symbol.
    fn credit_target_of(&mut self, buffer: &Identifier, target: &Identifier, scope: ScopeId) {
        let target_name = self.ctx.pools.ident(*target);
        if self
            .ctx
            .pools
            .ident(*buffer)
            .eq_ignore_ascii_case(target_name)
        {
            // The declare pass bound the buffer under this name, so only a
            // temp-table can answer it locally.
            if self
                .lookup_name(target_name, scope, &[NamespaceId::Tables])
                .is_none()
            {
                self.note_schema_table_name(target_name, target.span);
            }
            return;
        }
        let resolved = self.resolve_statement_ident(
            target,
            scope,
            &[NamespaceId::Buffers, NamespaceId::Tables],
            AccessMode::Read,
        );
        if resolved.is_none()
            && let Some(table) = self.note_schema_table_name(target_name, target.span)
        {
            self.note_site(target.span, SiteTarget::Table(table));
        }
    }

    /// Resolve `qualifier.field`. When the qualifier is a bare identifier,
    /// try `Buffers` (the common `table.field` / `buffer.field` case) and
    /// fall through to `Tables` (implicit default buffer); if neither
    /// resolves, fall back to the schema so a bare table name binds a
    /// synthesized default buffer. A resolved qualifier with a `table_id`
    /// link drives real field lookup against the schema — valid fields
    /// resolve to a synthesized `Field` symbol (typed from the schema),
    /// invalid fields are `NotInScope`. When schema is absent, the
    /// composite expression is `Unresolved { NoSchema }`.
    fn resolve_field_access(
        &mut self,
        qualifier_id: ExprId,
        field: &Identifier,
        expr_id: NodeId,
        scope: ScopeId,
        mode: AccessMode,
    ) {
        self.note_field_sites(qualifier_id, field, expr_id, mode);
        let qualifier = self.ctx.pools.expr(qualifier_id);
        // With two or more databases, `x` of `x.y` may be a database.
        let position = match &qualifier.kind {
            ExpressionKind::Identifier(qid)
                if self.ctx.schema_loaded && self.ctx.schema.is_multi() =>
            {
                let x = self.ctx.pools.ident(*qid);
                let span = Span {
                    start: qid.span.start,
                    end: field.span.end,
                };
                let step =
                    self.field_position_database(x, self.ctx.pools.ident(*field), span, scope);
                if let FieldPosition::Record(table) = step {
                    self.take_database_record((qualifier.id, qid), (expr_id, field), table);
                    return;
                }
                Some((step, x, qid.span))
            }
            _ => None,
        };
        // One call, so that it is inlined here.
        self.resolve_qualified_field(qualifier_id, (expr_id, field), scope, mode);
        match position {
            Some((FieldPosition::Field { no_file }, ..)) => {
                self.settle_database_field(qualifier.id, expr_id, no_file);
            }
            Some((_, x, span)) => self.note_field_qualifier(x, span, qualifier.id),
            None => {}
        }
    }

    /// The field `field` of the record that `qualifier_id` names.
    #[inline(always)]
    fn resolve_qualified_field(
        &mut self,
        qualifier_id: ExprId,
        (expr_id, field): (NodeId, &Identifier),
        scope: ScopeId,
        mode: AccessMode,
    ) {
        let qualifier = self.ctx.pools.expr(qualifier_id);
        // The qualifier is typically an Identifier (table/buffer name).
        // Non-identifier qualifiers (e.g. `foo():bar.baz`) are walked
        // normally; field is External and not recorded. A three-part
        // `database.table.field` is the one shape worth unpicking first,
        // because its qualifier is itself a FieldAccess.
        let ExpressionKind::Identifier(qid) = &qualifier.kind else {
            if self.resolve_db_qualified_field_access(qualifier, field, expr_id, scope, mode) {
                return;
            }
            self.walk_expression(qualifier_id, scope, AccessMode::Read);
            return;
        };

        let qfolded = self.fid(qid);
        // 1. Try Buffers (DEFINE BUFFER, FOR EACH implicit, schema default
        //    buffer), then Tables.
        let qresolved = qfolded.and_then(|qfolded| {
            self.tree
                .resolve(scope, NamespaceId::Buffers, qfolded)
                .or_else(|| self.tree.resolve(scope, NamespaceId::Tables, qfolded))
        });

        match qresolved {
            Some(qsym) => {
                // Qualifier bound to a local buffer/table symbol; record the
                // qualifier Expression's NodeId as resolved. The outer
                // `expr_id` (the FieldAccess Expression) is where the field
                // reference lives.
                self.references
                    .insert(qualifier.id, Resolution::Resolved(qsym));
                self.note_default_record(qsym, qid.span);
                self.bump_count(qsym, AccessMode::Read);

                let resolution = self.field_resolution(qsym, field, mode);
                self.references.insert(expr_id, resolution);
            }
            None => {
                let qatom = self.atom_of_ident(qid, qfolded);
                // An inherited buffer or temp-table, tried after the scope
                // chain and before the schema, as on the bare-name path.
                if let Some(class) = self.current_class {
                    match self.lookup_inherited(
                        class,
                        &[NamespaceId::Buffers, NamespaceId::Tables],
                        qid,
                    ) {
                        InheritedLookup::Member(qsym) => {
                            self.references
                                .insert(qualifier.id, Resolution::Resolved(qsym));
                            self.bump_count(qsym, AccessMode::Read);
                            let resolution = self.field_resolution(qsym, field, mode);
                            self.references.insert(expr_id, resolution);
                            return;
                        }
                        InheritedLookup::Inaccessible => {
                            for (id, name) in
                                [(qualifier.id, qatom), (expr_id, self.atom_of(field))]
                            {
                                self.references.insert(
                                    id,
                                    Resolution::Unresolved {
                                        name,
                                        reason: UnresolvedReason::PresentButUnusable,
                                    },
                                );
                            }
                            return;
                        }
                        InheritedLookup::Absent => {}
                    }
                }
                // Schema fallback for the bare `Customer.Name` case: the
                // qualifier is no local buffer/table, but if it names a
                // schema table it binds a synthesized default buffer and
                // the field resolves through the same lookup as the
                // resolved-qualifier arm. Without this, bare table.field
                // references were a double false positive (LINT0001 on the
                // qualifier *and* LINT0003 on the field).
                if self.ctx.schema_loaded && self.ctx.schema.is_multi() {
                    let span = Span {
                        start: qid.span.start,
                        end: field.span.end,
                    };
                    if !self.is_chain_link(span)
                        && self.names_no_record(&qatom)
                        && self.read_unknown_qualifier(&qatom, self.ctx.pools.ident(*field), span)
                    {
                        let field_atom = self.atom_of(field);
                        self.suppress([(qualifier.id, qatom), (expr_id, field_atom)]);
                        return;
                    }
                    match self.multi_table(&qatom, qid.span) {
                        MultiTable::One(tid) => {
                            let bsym = self.synth_table_buffer_symbol(tid, &qatom, qid);
                            self.references
                                .insert(qualifier.id, Resolution::Resolved(bsym));
                            self.bump_count(bsym, AccessMode::Read);
                            let resolution = self.field_resolution(bsym, field, mode);
                            self.references.insert(expr_id, resolution);
                            return;
                        }
                        MultiTable::NotKnown => {
                            let field_atom = self.atom_of(field);
                            self.suppress([(qualifier.id, qatom), (expr_id, field_atom)]);
                            return;
                        }
                        MultiTable::Absent => {}
                    }
                }
                if self.ctx.schema_loaded
                    && !self.ctx.schema.is_multi()
                    && let Some(tid) = self.ctx.schema.resolve_table(&qatom)
                {
                    let bsym = self.synth_table_buffer_symbol(tid, &qatom, qid);
                    self.references
                        .insert(qualifier.id, Resolution::Resolved(bsym));
                    self.bump_count(bsym, AccessMode::Read);
                    let resolution = self.field_resolution(bsym, field, mode);
                    self.references.insert(expr_id, resolution);
                    self.open_record_of_field(tid);
                    return;
                }
                // Unknown qualifier — either schema-absent buffer (NoSchema)
                // or truly undefined (NotInScope). Without schema, buffers
                // fall through to NoSchema; with schema they're NotInScope.
                let reason = if self.ctx.schema_loaded {
                    UnresolvedReason::NotInScope
                } else {
                    UnresolvedReason::NoSchema
                };
                self.references.insert(
                    qualifier.id,
                    Resolution::Unresolved {
                        name: qatom.clone(),
                        reason,
                    },
                );
                let field_atom = self.atom_of(field);
                self.references.insert(
                    expr_id,
                    Resolution::Unresolved {
                        name: field_atom,
                        reason,
                    },
                );
                if reason == UnresolvedReason::NotInScope {
                    self.note_miss_in_opaque_class(qualifier.id);
                    self.note_miss_in_opaque_class(expr_id);
                    // `db.table`, the record of `AVAILABLE db.table` or
                    // `BUFFER db.table`: the whole is the table.
                    let written = fold_atom(self.ctx.pools.ident(*field));
                    if !self.ctx.schema.is_multi()
                        && let Some(table) = self.ctx.schema.resolve_table(&written)
                    {
                        if self.may_be_a_field_of_a_hidden_record(qid) {
                            self.note_lookup(SemanticLookup {
                                span: field.span,
                                table,
                                named: Named::UnplacedTable,
                            });
                        } else {
                            self.note_written_table(table, field.span);
                        }
                    }
                }
            }
        }
    }

    /// `held.plain` where the file does not show what `held` is: it is a field
    /// of a record as likely as the table of a database.
    fn may_be_a_field_of_a_hidden_record(&mut self, qualifier: &Identifier) -> bool {
        let before = self.ctx.source[..qualifier.span.start as usize].trim_end();
        let record_position = before
            .rsplit(|c: char| !c.is_ascii_alphabetic())
            .next()
            .is_some_and(|word| word.eq_ignore_ascii_case("buffer"));
        !record_position
            && !self
                .ctx
                .schema
                .names_database(self.ctx.pools.ident(*qualifier))
            && (!self.ctx.elided_includes.is_empty()
                || self.ctx.source_context.is_include_fragment()
                || self.ctx.parse_recovered
                || self.in_opaque_class())
    }

    /// Resolve the `database.table.field` shape, e.g. `dictdb._file._File-Name`.
    ///
    /// In expression position this parses left-associatively, so the outer
    /// `FieldAccess`'s qualifier is itself a `FieldAccess` whose own
    /// qualifier is the database name. Without this, `dictdb` was reported as
    /// an undefined symbol and `_file` as an unknown field of it — two
    /// findings for a reference that is entirely well-formed.
    ///
    /// Returns `true` when it took ownership of the expression.
    ///
    /// The database name is accepted without being checked, and recorded as
    /// [`UnresolvedReason::External`] — the codebase's marker for "we did not
    /// look". oxabl models one flat table namespace and has no notion of
    /// which database a table was dumped from, so there is nothing to check
    /// it against; claiming a bad database name would be a guess. Requiring
    /// the qualifier to resolve to nothing in scope keeps ordinary chained
    /// field access (`buffer.field.attribute`) on its existing path.
    fn resolve_db_qualified_field_access(
        &mut self,
        qualifier: &Expression,
        field: &Identifier,
        expr_id: NodeId,
        scope: ScopeId,
        mode: AccessMode,
    ) -> bool {
        if !self.ctx.schema_loaded {
            return false;
        }
        let ExpressionKind::FieldAccess {
            qualifier: db_expr_id,
            field: table,
        } = &qualifier.kind
        else {
            return false;
        };
        let db_expr = self.ctx.pools.expr(*db_expr_id);
        let ExpressionKind::Identifier(db) = &db_expr.kind else {
            return false;
        };
        let is_database = self
            .ctx
            .schema
            .database_named(&fold_atom(self.ctx.pools.ident(*db)))
            .is_some();

        // Someone has already answered for this node, so this is not a fresh
        // `database.table.field`: it is the tail of a walk that has its own
        // meaning for the chain. The case that matters is a package-qualified
        // static type used as a receiver -- `acme.security.Auth:Check()` --
        // where `walk_receiver` has already softened each package segment to
        // `External`. Without this check, a package segment that happens to
        // share a name with a table (`security`) would be read as a table
        // reference: it would mint a buffer symbol, emit a bogus
        // `schema_table` dependency edge for a file that never touches that
        // table, and report the type name as an unknown field of it.
        if self.references.get(db_expr.id).is_some() {
            return false;
        }

        // A name that is bound in this scope is a real symbol, not a
        // database: `b.field.attribute` must keep its current meaning.
        let db_name = self.fid(db);
        // A database wins over a name in scope (`database.table.field`).
        if !is_database && db_name.is_some_and(|name| self.is_bound(name, scope)) {
            return false;
        }

        // `database.buffer.field`. Where no database name is known for the qualifier, the
        // field must be real: a package-qualified type has the same shape.
        if let Some((buffer, record)) = qualified_buffer(
            self.ctx.schema,
            (self.tree, &*self.symbols),
            (self.ctx.pools.ident(*db), self.ctx.pools.ident(*table)),
            scope,
        ) && (self.ctx.schema.is_multi()
            || self.ctx.schema.names_database(self.ctx.pools.ident(*db))
            || self.table_has_field(record, field))
        {
            self.soften_database_name(db_expr.id, db);
            self.references
                .insert(qualifier.id, Resolution::Resolved(buffer));
            self.note_site_as(table.span, SiteTarget::Symbol(buffer), AccessMode::Read);
            self.bump_count(buffer, AccessMode::Read);
            let resolution = self.field_resolution(buffer, field, mode);
            self.references.insert(expr_id, resolution);
            return true;
        }

        let database = (db_expr.id, db);
        let record = (qualifier.id, table);
        if self.ctx.schema.is_multi() {
            return self.resolve_multi_field_access(database, record, (expr_id, field), mode);
        }
        self.resolve_single_field_access(database, record, (expr_id, field), mode)
    }

    /// [`Self::resolve_db_qualified_field_access`] with one database, whose name oxabl does
    /// not check: the chain is a field access only when the table has the field.
    fn resolve_single_field_access(
        &mut self,
        (db_node, db): (NodeId, &Identifier),
        (record_node, table): (NodeId, &Identifier),
        (expr_id, field): (NodeId, &Identifier),
        mode: AccessMode,
    ) -> bool {
        let db_name = self.fid(db);
        let table_atom = self.atom_of(table);
        let Some(tid) = self.ctx.schema.resolve_table(&table_atom) else {
            return false;
        };

        // The middle segment naming a table is not enough on its own: a
        // package-qualified static type (`acme.security.Auth`) has the same
        // three-part shape, and a package segment can collide with a table
        // name. Require the *whole* chain to make sense as a table reference
        // -- the field has to be a real field of that table -- and decline
        // otherwise, leaving the expression on its existing path.
        //
        // This is checked against the schema rather than by minting and
        // rolling back, because `synth_table_buffer_symbol` would leave a
        // buffer symbol carrying a `table_id` behind, and the index emits a
        // schema dependency edge for every such symbol. A file would then
        // claim to depend on a table it never mentions.
        //
        // The cost is that a database-qualified reference to a field that
        // does *not* exist falls back to the older, noisier diagnostics
        // rather than one precise unknown-field finding. That only affects
        // code that is already wrong, and a worse message on broken code is a
        // better trade than a finding on correct code.
        let field_is_real = self
            .ctx
            .schema
            .get_by_id(tid)
            .map(|t| {
                matches!(
                    t.resolve_field(&fold_atom(self.ctx.pools.ident(*field))),
                    FieldResolution::Unique(_)
                )
            })
            .unwrap_or(false);
        if !field_is_real {
            return false;
        }

        self.references.insert(
            db_node,
            Resolution::Unresolved {
                name: self.atom_of_ident(db, db_name),
                reason: UnresolvedReason::External,
            },
        );
        let bsym = self.synth_table_buffer_symbol(tid, &table_atom, table);
        self.references
            .insert(record_node, Resolution::Resolved(bsym));
        self.bump_count(bsym, AccessMode::Read);
        let resolution = self.field_resolution(bsym, field, mode);
        self.references.insert(expr_id, resolution);
        self.open_record_of_field(tid);
        true
    }

    fn table_has_field(&self, table: TableId, field: &Identifier) -> bool {
        self.ctx.schema.get_by_id(table).is_some_and(|row| {
            matches!(
                row.resolve_field(&fold_atom(self.ctx.pools.ident(*field))),
                FieldResolution::Unique(_)
            )
        })
    }

    /// The database name in front of a record: oxabl does not check it.
    fn soften_database_name(&mut self, node: NodeId, db: &Identifier) {
        let name = self.fid(db);
        let name = self.atom_of_ident(db, name);
        self.references.insert(
            node,
            Resolution::Unresolved {
                name,
                reason: UnresolvedReason::External,
            },
        );
    }

    /// `database.buffer` where only a record can stand.
    fn take_qualified_buffer(
        &mut self,
        operand: NodeId,
        (db_node, db): (NodeId, &Identifier),
        name: &Identifier,
        scope: ScopeId,
    ) -> bool {
        let written = (self.ctx.pools.ident(*db), self.ctx.pools.ident(*name));
        let declared = (self.tree, &*self.symbols);
        let Some((buffer, _)) = qualified_buffer(self.ctx.schema, declared, written, scope) else {
            return false;
        };
        self.soften_database_name(db_node, db);
        self.references
            .insert(operand, Resolution::Resolved(buffer));
        self.note_site_as(name.span, SiteTarget::Symbol(buffer), AccessMode::Read);
        self.bump_count(buffer, AccessMode::Read);
        true
    }

    /// Whether `name` is a record or a value in `scope`.
    fn is_bound(&self, name: FoldedNameId, scope: ScopeId) -> bool {
        [
            NamespaceId::Buffers,
            NamespaceId::Tables,
            NamespaceId::Values,
        ]
        .iter()
        .any(|ns| self.tree.resolve(scope, *ns, name).is_some())
    }

    /// [`Self::resolve_db_qualified_field_access`] with two or more databases.
    /// Under a qualifier that names a database, `q.t` is the record whatever
    /// its fields are. Any other qualifier takes the chain only when a table
    /// that `t` may be has the field, or may have it: a package-qualified type
    /// has the same shape.
    fn resolve_multi_field_access(
        &mut self,
        (db_node, db): (NodeId, &Identifier),
        (record_node, table): (NodeId, &Identifier),
        (expr_id, field): (NodeId, &Identifier),
        mode: AccessMode,
    ) -> bool {
        let schema = self.ctx.schema;
        let db_atom = self.atom_of(db);
        let table_atom = self.atom_of(table);
        let field_atom = self.atom_of(field);
        if schema.database_named(&db_atom).is_none() {
            let (candidates, _) = schema.table_candidates(&table_atom);
            let has_field = candidates.iter().any(|&id| {
                schema.get_by_id(id).is_some_and(|row| {
                    matches!(row.resolve_field(&field_atom), FieldResolution::Unique(_))
                })
            });
            if !has_field {
                return false;
            }
        }
        let written = [db_atom.as_ref(), table_atom.as_ref()].join(".");
        let span = Span {
            start: db.span.start,
            end: table.span.end,
        };
        match self.multi_table(&written, span) {
            MultiTable::One(tid) => {
                self.suppress([(db_node, db_atom)]);
                let bsym = self.synth_table_buffer_symbol(tid, &table_atom, table);
                self.references
                    .insert(record_node, Resolution::Resolved(bsym));
                self.bump_count(bsym, AccessMode::Read);
                let resolution = self.field_resolution(bsym, field, mode);
                self.references.insert(expr_id, resolution);
                true
            }
            MultiTable::NotKnown => {
                self.suppress([
                    (db_node, db_atom),
                    (record_node, table_atom),
                    (expr_id, field_atom),
                ]);
                true
            }
            MultiTable::Absent => false,
        }
    }

    /// Resolve the bare name `atom` as a record of a schema of two or more
    /// databases. `false` when no database holds it and none could.
    fn resolve_multi_name(
        &mut self,
        atom: &OxablAtom,
        id: &Identifier,
        expr_id: NodeId,
        mode: AccessMode,
    ) -> bool {
        match self.multi_table(atom, id.span) {
            MultiTable::One(tid) => {
                let bsym = self.synth_table_buffer_symbol(tid, atom, id);
                self.references.insert(expr_id, Resolution::Resolved(bsym));
                self.bump_count(bsym, mode);
            }
            MultiTable::NotKnown => self.suppress([(expr_id, atom.clone())]),
            MultiTable::Absent => return false,
        }
        true
    }

    /// Whether `atom` stands where a field may and more than one table answers
    /// it, with no bound name to choose one.
    fn takes_field_of_scope(&mut self, atom: &OxablAtom) -> bool {
        if !self.ctx.schema_loaded || atom.contains('.') {
            return false;
        }
        if self.ctx.schema.tables_named(atom).len() < 2 {
            return false;
        }
        let place = self.driver().map(|driver| driver.at.place);
        if !matches!(place, Some(Place::Operand(operand, _)) if operand.takes_field()) {
            return false;
        }
        matches!(
            self.peek_table(atom),
            Some(TableResolution::Ambiguous { .. })
        )
    }

    /// Whether `written` is a field of a record in scope and no table, as
    /// [`Self::resolve_field_over_tables`] reads it.
    fn reads_field_of_scope(&mut self, written: &str, scope: ScopeId) -> bool {
        let atom = fold_atom(written);
        if !self.takes_field_of_scope(&atom) {
            return false;
        }
        let name = self.tree.names().lookup(&atom);
        !matches!(
            self.find_bare_field((name, &atom), scope),
            FoundField::Absent
        )
    }

    /// Resolve `name` as the field of a record in scope. `false` when no record
    /// there has one, so that the name stays the tables that answer it.
    fn resolve_field_over_tables(
        &mut self,
        (atom, id): (&OxablAtom, &Identifier),
        expr_id: NodeId,
        scope: ScopeId,
        mode: AccessMode,
    ) -> bool {
        let folded = self.fid(id);
        let reason = match self.resolve_bare_block_field(folded, atom, id, scope) {
            BareField::Field(fsym) => {
                self.references.insert(expr_id, Resolution::Resolved(fsym));
                self.bump_count(fsym, mode);
                return true;
            }
            // The compiler refuses the field, or oxabl does not know it.
            BareField::Ambiguous => UnresolvedReason::PresentButUnusable,
            BareField::Unknown => UnresolvedReason::External,
            BareField::Absent => return false,
        };
        let name = atom.clone();
        self.references
            .insert(expr_id, Resolution::Unresolved { name, reason });
        true
    }

    /// Record each node as `External`, the state that no rule reports.
    fn suppress<const N: usize>(&mut self, nodes: [(NodeId, OxablAtom); N]) {
        for (node, name) in nodes {
            self.references.insert(
                node,
                Resolution::Unresolved {
                    name,
                    reason: UnresolvedReason::External,
                },
            );
        }
    }

    /// The record that `written` at `span` names in a schema of two or more
    /// databases, kept in [`Semantic::table_resolutions`](crate::Semantic).
    fn multi_table(&mut self, written: &str, span: Span) -> MultiTable {
        self.multi_table_as(written, span, LookupKind::Record)
    }

    /// [`Self::multi_table`] with the kind of lookup that the key records.
    fn multi_table_as(&mut self, written: &str, span: Span, kind: LookupKind) -> MultiTable {
        let Some((resolution, key)) = self.multi_resolve(written, span, kind) else {
            return MultiTable::Absent;
        };
        let found = match resolution {
            TableResolution::One(id) => MultiTable::One(id),
            TableResolution::Uncertain { .. }
            | TableResolution::Ambiguous { .. }
            | TableResolution::NotKnown { .. } => MultiTable::NotKnown,
        };
        self.records()
            .table_resolutions
            .entry(span)
            .or_insert((resolution, key));
        found
    }

    fn records(&mut self) -> &mut DatabaseRecords {
        let lazy = self.lazy.get_or_insert_with(Default::default);
        lazy.records.databases_mut()
    }

    /// Keep an answer that no lookup gave: the field-position order found
    /// that the name is not known.
    fn record_not_known(
        &mut self,
        written: &str,
        span: Span,
        resolution: TableResolution,
        key: LookupKey,
    ) {
        let schema = self.ctx.schema;
        let found = (resolution, key);
        self.scope_bound_record(&found.0);
        if let Some(driver) = self.driver() {
            driver.refer(schema, span.start, written, &found);
        }
        self.records()
            .table_resolutions
            .entry(span)
            .or_insert(found);
    }

    /// What `written` at `span` means where the walk stands: a bound default
    /// buffer comes before the schema. The bindings get the use.
    fn multi_resolve(
        &mut self,
        written: &str,
        span: Span,
        kind: LookupKind,
    ) -> Option<(TableResolution, LookupKey)> {
        let schema = self.ctx.schema;
        debug_assert!(schema.is_multi());
        let (mut found, mut key) = table_use(schema, written)?;
        key.kind = kind;
        if let Some(TableResolution::NotKnown {
            qualifier_key: Some(qualifier_key),
            ..
        }) = &mut found
        {
            qualifier_key.kind = kind;
        }
        let (binding, row) = self
            .driver()
            .map_or((Binding::None, Binding::None), |driver| {
                driver.lookup(schema, written)
            });
        if row != Binding::None {
            let lazy = self.lazy.get_or_insert_with(Default::default);
            lazy.records
                .databases_mut()
                .table_bindings
                .entry(span)
                .or_insert(row);
        }
        let includer = self.ctx.source_context.is_include_fragment() && self.in_main_block;
        let resolution = match bound_resolution(schema, written, binding) {
            // The includer of this file may bind the name.
            Some(TableResolution::NotKnown {
                candidates,
                truncated,
                reason: NotKnownReason::Binding,
                qualifier_key,
            }) if includer => TableResolution::NotKnown {
                candidates,
                truncated,
                reason: NotKnownReason::Fragment,
                qualifier_key,
            },
            // A buffer of an includer or of a base class hides both default
            // buffers of the name.
            Some(bound @ TableResolution::Ambiguous { .. }) => self.doubt_unread(written, bound),
            Some(bound) => bound,
            None => {
                let Some(found) = found else {
                    self.records().unanswered_lookups.insert((span, key));
                    return None;
                };
                self.doubt_unread(written, found)
            }
        };
        let found = (resolution, key);
        self.scope_bound_record(&found.0);
        if let Some(driver) = self.driver() {
            driver.refer(schema, span.start, written, &found);
        }
        Some(found)
    }

    /// Put the record of a use in scope for the bare fields after it, with two
    /// or more databases. A block header and a trigger open a certain table
    /// where one database does.
    fn scope_bound_record(&mut self, resolution: &TableResolution) {
        let Some(driver) = self.driver() else {
            return;
        };
        let place = driver.at.place;
        let (opens, may_open) = match place {
            Place::Operand(operand, _) => match cell(driver.at.form, operand, driver.unit()) {
                Cell::Open => (true, true),
                Cell::Taint => (false, true),
                Cell::None | Cell::Record | Cell::Query | Cell::Error => (false, false),
            },
            Place::Header(_) | Place::Event(_) => (false, true),
            Place::Unread => (false, false),
        };
        if !may_open {
            return;
        }
        let tables: &[TableId] = match resolution {
            TableResolution::One(id) => match place {
                Place::Header(_) | Place::Event(_) => return,
                _ if opens => return self.records_in_scope().open(*id),
                _ => std::slice::from_ref(id),
            },
            TableResolution::Uncertain { best, .. } => std::slice::from_ref(best),
            TableResolution::Ambiguous { candidates, .. }
            | TableResolution::NotKnown { candidates, .. } => candidates,
        };
        self.records_in_scope().doubt(tables);
    }

    /// The table that `written` names with two or more databases, when only one
    /// is possible. The name is no use of the table: it is not kept, and the
    /// default buffers do not get it.
    fn certain_table(&mut self, written: &str) -> Option<TableId> {
        match self.peek_table(written)? {
            TableResolution::One(id) => Some(id),
            TableResolution::Uncertain { .. }
            | TableResolution::Ambiguous { .. }
            | TableResolution::NotKnown { .. } => None,
        }
    }

    /// What [`Self::multi_resolve`] would answer for `written`, with no use
    /// kept.
    fn peek_table(&mut self, written: &str) -> Option<TableResolution> {
        let schema = self.ctx.schema;
        let (found, _) = table_use(schema, written)?;
        let driver = self.lazy.as_deref().and_then(|lazy| lazy.driver.as_deref());
        let binding = driver.map_or(Binding::None, |driver| driver.lookup(schema, written).0);
        match bound_resolution(schema, written, binding) {
            Some(bound) => Some(bound),
            None => Some(self.doubt_unread(written, found?)),
        }
    }

    fn driver(&mut self) -> Option<&mut Driver> {
        self.lazy.as_mut()?.driver.as_deref_mut()
    }

    /// Start the bound default buffers of a schema of two or more databases.
    fn start_bindings(&mut self, program: StmtList) {
        if !self.ctx.schema.is_multi() {
            return;
        }
        debug_assert!(
            self.ctx.dropped_ranges.is_some(),
            "a schema of two or more databases needs `with_dropped_ranges`"
        );
        let class_file = self.ctx.pools.stmt_iter(program).any(|stmt| {
            matches!(
                stmt.kind,
                StatementKind::Class { .. } | StatementKind::Interface { .. }
            )
        });
        let unit = if class_file {
            UnitKind::ClassBody
        } else {
            UnitKind::Main
        };
        let opaque = !class_file && self.ctx.source_context.is_include_fragment();
        let ranges = self.ctx.dropped_ranges.unwrap_or_default();
        let driver = Driver::new(self.ctx.source, ranges, unit, opaque);
        self.lazy.get_or_insert_with(Default::default).driver = Some(driver);
    }

    /// Read the dropped ranges that no statement holds.
    fn finish_bindings(&mut self) {
        if self.driver().is_none() {
            return;
        }
        self.in_main_block = true;
        self.read_ranges(
            Span {
                start: 0,
                end: u32::MAX,
            },
            u32::MAX,
            ScopeId::ROOT,
        );
        debug_assert!(self.driver().is_none_or(|driver| driver.read_all()));
        if let Some(lazy) = self.lazy.as_mut()
            && let Some(driver) = lazy.driver.as_deref_mut()
        {
            lazy.records.databases_mut().binding_log = std::mem::take(&mut driver.log);
        }
    }

    /// Walk with the names that `walk` looks up at `place`.
    fn in_place(&mut self, place: Place, walk: impl FnOnce(&mut Self)) {
        let outer = self
            .driver()
            .map(|driver| std::mem::replace(&mut driver.at.place, place));
        walk(self);
        if let (Some(outer), Some(driver)) = (outer, self.driver()) {
            driver.at.place = outer;
        }
    }

    /// [`Self::in_place`] for an operand of a statement.
    fn at_operand(&mut self, operand: Operand, walk: impl FnOnce(&mut Self)) {
        self.in_place(Place::Operand(operand, TaintAt::Statement), walk);
    }

    /// The text of an accessor. That of its statements would not do: `GET.`
    /// has none, and an empty span at byte 0 is a unit before every place.
    fn scope_text(&self, scope: ScopeId) -> Span {
        let span = self.tree.get(scope).span;
        Span {
            start: span.start,
            end: span.end,
        }
    }

    /// Walk a unit that is a part of its statement.
    fn in_unit(&mut self, unit: UnitKind, span: Span, walk: impl FnOnce(&mut Self)) {
        if let Some(driver) = self.driver() {
            driver.enter_unit(unit, span.start);
        }
        self.in_record_routine(walk);
        if let Some(driver) = self.driver() {
            driver.leave_unit(span.end);
        }
    }

    /// The buffers and temp-tables of the file that `FOR` of a `DO` or
    /// `REPEAT` header names. A table of the schema is read apart.
    fn read_strong_buffers(&mut self, records: HeaderRecordList, block: ScopeId) {
        let namespaces = [NamespaceId::Buffers, NamespaceId::Tables];
        for record in self.ctx.pools.stmts.header_records(records) {
            let text = self.ctx.pools.ident(record.name);
            if record.strength == HeaderStrength::Strong
                && let Some(sym) = self.lookup_name(text, block, &namespaces)
                && !self
                    .symbols
                    .get(sym)
                    .flags
                    .contains(SymbolFlags::DEFAULT_RECORD)
            {
                self.resolve_statement_ident(&record.name, block, &namespaces, AccessMode::Read);
            }
        }
    }

    /// The tables that the header of a `DO` or `REPEAT` block names, with two
    /// or more databases.
    #[inline(always)]
    fn bind_header_records(&mut self, stmt: &Statement, records: HeaderRecordList, scope: ScopeId) {
        if self.ctx.schema.is_multi() {
            self.bind_each_header_record(stmt, records, scope);
        }
    }

    fn bind_each_header_record(
        &mut self,
        stmt: &Statement,
        records: HeaderRecordList,
        scope: ScopeId,
    ) {
        for record in self.ctx.pools.stmts.header_records(records) {
            let form = StatementForm::of_header(&stmt.kind, record.strength);
            self.bind_header_name(form, &record.name, scope);
        }
    }

    /// One table of a block header: a default buffer unless a buffer in scope
    /// has the name.
    fn bind_header_name(&mut self, form: StatementForm, name: &Identifier, scope: ScopeId) {
        let text = self.ctx.pools.ident(*name);
        if self.is_local_name(text, scope) {
            return;
        }
        self.in_place(Place::Header(form), |walker| {
            walker.schema_default_buffer_named(text, name.span, AccessMode::Read);
        });
    }

    /// Read the header of a block statement before its body: the table
    /// operands that no node holds.
    #[inline(always)]
    fn read_block_header(&mut self, stmt: &Statement, body: StmtList, scope: ScopeId) {
        if self.ctx.schema.is_multi() {
            self.read_header_operands(stmt, body, scope);
        }
    }

    fn read_header_operands(&mut self, stmt: &Statement, body: StmtList, scope: ScopeId) {
        let first = self.ctx.pools.stmt_iter(body).next();
        let end = first.map_or(stmt.span.end, |first| first.span.start);
        self.read_operands(stmt, end, scope);
    }

    /// Read the table operands of `stmt` that no node holds, up to `end`.
    fn read_operands(&mut self, stmt: &Statement, end: u32, scope: ScopeId) {
        let (source, pools) = (self.ctx.source, self.ctx.pools);
        let ranges = self.ctx.dropped_ranges.unwrap_or_default();
        let Some(driver) = self.driver() else {
            return;
        };
        let claimed = driver.claim(ranges, stmt.span.start, end);
        let operands = statement_operands(stmt, &pools.stmts, &claimed, &driver.tokens, source);
        let truncated = operands.truncated;
        if truncated {
            driver.give_up(stmt.span.start);
        }
        let (form, at) = match &stmt.kind {
            StatementKind::ForEach { .. } => (StatementForm::ForEach, TaintAt::Header),
            StatementKind::Do { records, .. } | StatementKind::Repeat { records, .. } => pools
                .stmts
                .header_records(*records)
                .first()
                .map_or((driver.at.form, TaintAt::Statement), |record| {
                    let form = StatementForm::of_header(&stmt.kind, record.strength);
                    (form, TaintAt::Header)
                }),
            _ => (driver.at.form, TaintAt::Statement),
        };
        for operand in &operands.operands {
            self.read_operand(operand, form, at, scope);
        }
        if truncated {
            self.records().operands_truncated = true;
        }
    }

    /// Read the dropped ranges of `span`, up to `end`, that no statement has read.
    fn read_ranges(&mut self, span: Span, end: u32, scope: ScopeId) {
        let source = self.ctx.source;
        let ranges = self.ctx.dropped_ranges.unwrap_or_default();
        let Some(driver) = self.driver() else {
            return;
        };
        for range in driver.claim(ranges, span.start, end) {
            let Some(driver) = self.driver() else {
                return;
            };
            let operands = range_operands(range, &driver.tokens, source);
            let truncated = operands.truncated;
            if truncated {
                driver.give_up(range.start);
            }
            let form = driver.at.form;
            for operand in &operands.operands {
                self.read_operand(operand, form, TaintAt::Statement, scope);
            }
            if truncated {
                self.records().operands_truncated = true;
            }
        }
    }

    /// One operand of the text of a statement of `form`.
    fn read_operand(
        &mut self,
        operand: &TableOperand,
        form: StatementForm,
        at: TaintAt,
        scope: ScopeId,
    ) {
        // The walk reads an `OF` operand from the AST.
        if operand.place == Operand::Of {
            return;
        }
        let Some(written) = self.operand_table(&operand.written, scope) else {
            return;
        };
        let Some(driver) = self.driver() else {
            return;
        };
        let outer = driver.at;
        driver.at = Position {
            form,
            place: Place::Operand(operand.place, at),
        };
        if !self.reads_field_of_scope(&operand.written, scope)
            && let Some(found) = self.multi_resolve(written, operand.span, LookupKind::Record)
        {
            let lazy = self.lazy.get_or_insert_with(Default::default);
            lazy.records
                .databases_mut()
                .operand_resolutions
                .insert(operand.span, found);
            if names_a_table(form, operand.place, &operand.written) {
                lazy.records
                    .databases_mut()
                    .table_operands
                    .insert(operand.span);
            }
        }
        if let Some(driver) = self.driver() {
            driver.at = outer;
        }
    }

    /// The part of the dotted name `written` that names a table of a database,
    /// if any does: `t`, `t` of `t.f`, or `db.t`.
    fn operand_table<'t>(&mut self, written: &'t str, scope: ScopeId) -> Option<&'t str> {
        let schema = self.ctx.schema;
        let mut parts = written.split('.');
        let first = parts.next()?;
        if self.is_local_name(first, scope) {
            return None;
        }
        let Some(second) = parts.next() else {
            return Some(first);
        };
        let through_second = written.get(..first.len() + 1 + second.len())?;
        match parts.next() {
            // `db.t.f`
            Some(_) => parts.next().is_none().then_some(through_second),
            None => {
                let second_atom = fold_atom(second);
                // A database is read before a field of the same spelling.
                if let Some(database) = schema.database_named(&fold_atom(first))
                    && !matches!(
                        schema
                            .lookup_table(&second_atom, DatabaseScope::In(database))
                            .lookup,
                        Lookup::None
                    )
                {
                    return Some(written);
                }
                let has_field = schema.tables_named(&fold_atom(first)).iter().any(|&id| {
                    schema.get_by_id(id).is_some_and(|table| {
                        matches!(
                            table.resolve_field(&second_atom),
                            FieldResolution::Unique(_)
                        )
                    })
                });
                if has_field {
                    Some(first)
                } else if schema.database_named(&fold_atom(first)).is_some() {
                    Some(written)
                } else if table_use(schema, first).is_some_and(|(found, _)| found.is_some()) {
                    Some(first)
                } else {
                    Some(written)
                }
            }
        }
    }

    /// `resolution`, or `NotKnown` when a buffer that oxabl did not read, one
    /// of an includer or of a base class, may answer the unqualified `written`.
    fn doubt_unread(&mut self, written: &str, resolution: TableResolution) -> TableResolution {
        let fragment = self.ctx.source_context.is_include_fragment();
        let (candidates, truncated, reason) = match resolution {
            TableResolution::Ambiguous {
                candidates,
                truncated,
            } if fragment => (candidates, truncated, NotKnownReason::Fragment),
            TableResolution::Ambiguous {
                candidates,
                truncated,
            } if self.in_opaque_class() => (candidates, truncated, NotKnownReason::UnreadBase),
            TableResolution::One(id)
                if fragment && self.in_main_block && abbreviates(self.ctx.schema, written, id) =>
            {
                ([id].into_iter().collect(), false, NotKnownReason::Fragment)
            }
            other => return other,
        };
        TableResolution::NotKnown {
            candidates,
            truncated,
            reason,
            qualifier_key: None,
        }
    }

    /// The table of the record name `written` at `span`, when one is certain.
    /// One database takes the name or an abbreviation of it.
    fn record_table(&mut self, written: &str, span: Span) -> Option<TableId> {
        if !self.ctx.schema.is_multi() {
            return self.ctx.schema.resolve_table(&fold_atom(written));
        }
        match self.multi_table(written, span) {
            MultiTable::One(id) => Some(id),
            MultiTable::NotKnown | MultiTable::Absent => None,
        }
    }

    /// Resolve `database.table` where only a record can stand, as in
    /// `AVAILABLE sports.customer`. It has the shape of `table.field`, so the
    /// ordinary path reports the database and the table as unknown names.
    ///
    /// Returns `true` when it took ownership of the expression. It declines
    /// when the first part is a name in scope or a table that has the field:
    /// both have a meaning of their own.
    fn resolve_db_qualified_record(&mut self, operand: &Expression, scope: ScopeId) -> bool {
        let ExpressionKind::FieldAccess {
            qualifier,
            field: table,
        } = &operand.kind
        else {
            return false;
        };
        let db_expr = self.ctx.pools.expr(*qualifier);
        let ExpressionKind::Identifier(db) = &db_expr.kind else {
            return false;
        };
        let db_text = self.ctx.pools.ident(*db);
        if self.ctx.schema_loaded && self.ctx.schema.is_multi() {
            return self.resolve_multi_record(operand.id, (db_expr.id, db), table, scope);
        }
        if !self.ctx.schema_loaded || self.is_local_name(db_text, scope) {
            return false;
        }
        if self.take_qualified_buffer(operand.id, (db_expr.id, db), table, scope) {
            return true;
        }
        let schema = self.ctx.schema;
        let table_atom = self.atom_of(table);
        let is_field = schema
            .resolve_table(&fold_atom(db_text))
            .and_then(|id| schema.get_by_id(id))
            .is_some_and(|row| {
                matches!(row.resolve_field(&table_atom), FieldResolution::Unique(_))
            });
        let Some(tid) = schema.resolve_table(&table_atom).filter(|_| !is_field) else {
            return false;
        };
        let db_name = self.fid(db);
        self.references.insert(
            db_expr.id,
            Resolution::Unresolved {
                name: self.atom_of_ident(db, db_name),
                reason: UnresolvedReason::External,
            },
        );
        let record = self.synth_table_buffer_symbol(tid, &table_atom, table);
        self.references
            .insert(operand.id, Resolution::Resolved(record));
        self.note_site_as(table.span, SiteTarget::Symbol(record), AccessMode::Read);
        self.bump_count(record, AccessMode::Read);
        self.open_record(tid);
        true
    }

    /// [`Self::resolve_db_qualified_record`] with two or more databases. A
    /// qualifier that names a database makes `q.t` the record. Any other one
    /// does so only if it is no name in scope and no table with a field `t`.
    fn resolve_multi_record(
        &mut self,
        operand: NodeId,
        (db_node, db): (NodeId, &Identifier),
        table: &Identifier,
        scope: ScopeId,
    ) -> bool {
        if self.take_qualified_buffer(operand, (db_node, db), table, scope) {
            return true;
        }
        let schema = self.ctx.schema;
        let db_text = self.ctx.pools.ident(*db);
        let table_atom = self.atom_of(table);
        let span = Span {
            start: db.span.start,
            end: table.span.end,
        };
        match self.field_position_database(db_text, self.ctx.pools.ident(*table), span, scope) {
            FieldPosition::Record(found) => {
                self.take_database_record((db_node, db), (operand, table), found);
                return true;
            }
            FieldPosition::Field { .. } => return false,
            FieldPosition::NoDatabase => {
                let is_field = schema.tables_named(&fold_atom(db_text)).iter().any(|&id| {
                    schema.get_by_id(id).is_some_and(|row| {
                        matches!(row.resolve_field(&table_atom), FieldResolution::Unique(_))
                    })
                });
                if is_field || self.is_local_name(db_text, scope) {
                    return false;
                }
            }
        }
        let written = format!("{db_text}.{}", self.ctx.pools.ident(*table));
        let database = (db_node, self.atom_of(db));
        match self.multi_table_as(&written, span, LookupKind::FieldPosition) {
            MultiTable::One(id) => {
                self.suppress([database]);
                let record = self.synth_table_buffer_symbol(id, &table_atom, table);
                self.references
                    .insert(operand, Resolution::Resolved(record));
                self.note_site_as(table.span, SiteTarget::Symbol(record), AccessMode::Read);
                self.bump_count(record, AccessMode::Read);
            }
            MultiTable::NotKnown => self.suppress([database, (operand, table_atom)]),
            MultiTable::Absent => return false,
        }
        true
    }

    /// Resolve `field` against a resolved qualifier symbol. When the
    /// qualifier carries a `table_id` link and the schema is loaded, this
    /// performs real field lookup: a hit synthesizes (or reuses) a `Field`
    /// symbol typed from the schema; a miss is `NotInScope`. Qualifiers
    /// without a schema link (temp-table buffers, missing tables) keep the
    /// legacy `External` resolution; schema-absent stays `NoSchema`.
    ///
    /// `mode` is the access mode of the field reference; a resolved field
    /// symbol has its read/write count bumped accordingly so `oxabl analyze`
    /// reports real usage counts for schema fields (issue #60).
    fn field_resolution(
        &mut self,
        qsym: SymbolId,
        field: &Identifier,
        mode: AccessMode,
    ) -> Resolution {
        let resolution = self.record_field_resolution(qsym, field, mode);
        if matches!(resolution, Resolution::Unresolved { .. }) {
            self.note_temp_table_field(qsym, field, mode);
        }
        resolution
    }

    /// Record where a field of a temp-table is named through a qualifier. The
    /// resolution leaves such a field unresolved, so navigation needs the site,
    /// and the uses of a database field need the copy of it.
    fn note_temp_table_field(&mut self, qsym: SymbolId, field: &Identifier, mode: AccessMode) {
        // Without sites only the copy of a database field counts, and only a
        // `LIKE` clause makes one.
        if !self.ctx.record_sites && !self.symbols.has_temp_table_like() {
            return;
        }
        let Some(RecordSource::TempTable(tt)) = self.symbols.record_source(qsym) else {
            return;
        };
        let written = self.ctx.pools.ident(*field);
        let target = match self.temp_table_field(tt, written, 0) {
            Some(FieldHit::Declared(sym)) => SiteTarget::Symbol(sym),
            Some(FieldHit::Schema(tid, _)) => {
                self.note_copied_field(tid, written, field.span);
                SiteTarget::SchemaField(tid)
            }
            None => return,
        };
        self.note_site_as(field.span, target, mode);
    }

    fn record_field_resolution(
        &mut self,
        qsym: SymbolId,
        field: &Identifier,
        mode: AccessMode,
    ) -> Resolution {
        let field_atom = self.atom_of(field);
        match self.symbols.get(qsym).table_id {
            Some(tid) if self.ctx.schema_loaded => {
                // `ctx.schema` is a shared reference copied out of `self`,
                // so the field borrow is independent of the `&mut self`
                // needed by symbol synthesis below.
                let schema = self.ctx.schema;
                // ABL allows an unambiguous leading-substring abbreviation of a
                // field name, so resolve by exact-then-unique-prefix. An
                // ambiguous abbreviation (prefix matching 2+ fields) is not a
                // legal reference and stays unresolved, same as a true miss.
                match schema.get_by_id(tid).map(|t| t.resolve_field(&field_atom)) {
                    Some(FieldResolution::Unique(f)) => {
                        let resolved_ty = ResolvedType::from_schema_field(f);
                        let fsym = self.synth_field_symbol(tid, &field_atom, resolved_ty, field);
                        self.bump_count(fsym, mode);
                        Resolution::Resolved(fsym)
                    }
                    // Field not on the table, or an ambiguous abbreviation —
                    // genuinely unknown.
                    _ => Resolution::Unresolved {
                        name: field_atom,
                        reason: UnresolvedReason::NotInScope,
                    },
                }
            }
            // Qualifier resolved but has no schema link (temp-table buffer,
            // or buffer for a table absent from the schema) → preserve the
            // legacy behavior: External is skipped by every lint rule.
            _ if self.ctx.schema_loaded => Resolution::Unresolved {
                name: field_atom,
                reason: UnresolvedReason::External,
            },
            _ => Resolution::Unresolved {
                name: field_atom,
                reason: UnresolvedReason::NoSchema,
            },
        }
    }

    /// Resolve a sequence operand against the loaded schema's sequences.
    ///
    /// Without a schema nothing is known about sequences, so the answer is
    /// `NoSchema` rather than a claim that the name is undefined.
    fn resolve_sequence_operand(&mut self, op: &crate::SequenceOperand) {
        self.note_site(op.span, SiteTarget::Reference(op.expr.id));
        if self.ctx.schema_loaded && self.ctx.schema.is_multi() {
            return self.resolve_sequence_of_databases(op);
        }
        let atom = fold_atom(op.name);
        let resolution = if !self.ctx.schema_loaded {
            Resolution::Unresolved {
                name: atom,
                reason: UnresolvedReason::NoSchema,
            }
        } else if self.ctx.schema.get_sequence(&atom).is_some() {
            Resolution::Resolved(self.read_sequence(atom.clone(), atom, op.span))
        } else {
            Resolution::Unresolved {
                name: atom,
                reason: UnresolvedReason::NotInScope,
            }
        };
        self.references.insert(op.expr.id, resolution);
    }

    fn resolve_sequence_of_databases(&mut self, op: &crate::SequenceOperand) {
        let schema = self.ctx.schema;
        let name = fold_atom(op.name);
        let external = Resolution::Unresolved {
            name: name.clone(),
            reason: UnresolvedReason::External,
        };
        let resolution = match sequence_use(schema, op) {
            None => external,
            Some((None, key)) => {
                self.records().unanswered_lookups.insert((op.span, key));
                Resolution::Unresolved {
                    name,
                    reason: UnresolvedReason::NotInScope,
                }
            }
            Some((Some(found), key)) => {
                let resolution = match found {
                    SequenceResolution::One(id) => {
                        let cached = schema.qualified_sequence_key(id).clone();
                        Resolution::Resolved(self.read_sequence(cached, name, op.span))
                    }
                    SequenceResolution::Uncertain { .. }
                    | SequenceResolution::Ambiguous { .. }
                    | SequenceResolution::NotKnown { .. } => external,
                };
                self.records()
                    .sequence_resolutions
                    .insert(op.span, (found, key));
                resolution
            }
        };
        self.references.insert(op.expr.id, resolution);
    }

    /// The symbol of one sequence of the schema, which `cached` tells from
    /// every other, with one more read of it.
    fn read_sequence(&mut self, cached: OxablAtom, name: OxablAtom, span: Span) -> SymbolId {
        let cache = &mut self
            .lazy
            .get_or_insert_with(Default::default)
            .synth_sequences;
        let sym = match cache.get(&cached) {
            Some(&sym) => sym,
            None => {
                let sym = self.symbols.insert(Symbol::synthesized(
                    name,
                    NamespaceId::Values,
                    SymbolKind::Sequence,
                    VirtualSpan::new(span.start, span.end),
                ));
                cache.insert(cached, sym);
                sym
            }
        };
        self.bump_count(sym, AccessMode::Read);
        sym
    }

    /// Return the synthesized `Field` symbol for `(tid, field_atom)`,
    /// minting one on first use. [`Symbol::synthesized`] carries the conventions
    /// — a dummy declaration marking it non-user-declared, the same convention as
    /// built-ins, and the symbol table only, so name resolution never observes it.
    fn synth_field_symbol(
        &mut self,
        tid: TableId,
        field_atom: &OxablAtom,
        data_type: ResolvedType,
        use_site: &Identifier,
    ) -> SymbolId {
        if let Some(sym) = self.synth_fields.get(&(tid, field_atom.clone())) {
            return *sym;
        }
        let sym = self.symbols.insert(Symbol {
            data_type: Some(data_type),
            ..Symbol::synthesized(
                field_atom.clone(),
                NamespaceId::Values,
                SymbolKind::Field,
                identifier_span(use_site),
            )
        });
        self.synth_fields.insert((tid, field_atom.clone()), sym);
        if self.ctx.record_sites {
            self.symbols.record_field_table(sym, tid);
        }
        sym
    }

    /// Ask what `class`'s supertype chain says about `atom`, minting the member's
    /// symbol on first reference.
    ///
    /// The surface of a class is its workspace levels (read through the index) and its
    /// built-in levels (read from the catalog, with no index): the built-in rows of the name
    /// are added to the surface before a symbol is minted ([`Self::probe_builtin`]).
    ///
    /// [`InheritedLookup::Absent`] — leaving the caller's existing answer
    /// untouched — when nothing in the chain contributes the name, or when the
    /// contributed member lives in a namespace the reference site is not looking
    /// in. The last case is what keeps `foo()` from resolving to an inherited
    /// *property* and a bare `foo` from resolving to an inherited *method*.
    fn lookup_inherited(
        &mut self,
        class: SymbolId,
        namespaces: &[NamespaceId],
        use_site: &Identifier,
    ) -> InheritedLookup {
        // A built-in type is read by name, with no walk and no entry to prepare.
        if let Some(ty) = self.builtin_receiver(class) {
            return self.lookup_builtin_member((class, ty), namespaces, use_site);
        }
        // With no index, no built-in state and no class with a supertype, nothing can answer
        // but a member of `Progress.Lang.Object`, and most names are none: the answer is the
        // one that a file with no index always had.
        if !self.ctx.index_loaded
            && (!is_member_namespace(namespaces)
                || !self
                    .ctx
                    .pools
                    .names
                    .try_get(use_site.name)
                    .is_some_and(may_be_object_member))
            && self
                .cross_file
                .as_deref()
                .is_none_or(|cf| cf.builtin.is_none())
            && !self.symbols.has_resolved_supertypes()
        {
            return InheritedLookup::Absent;
        }
        if self.ctx.index_loaded {
            self.walk_member_surface(class);
            // A class of the file whose surface past its body is one built-in level: as with no
            // index, below.
            if let Some(ty) = self.single_plain_tail(class)
                && self
                    .cross_file()
                    .is_none_or(|cf| !cf.indexed_class_of.contains_key(&class))
            {
                return self.lookup_rows_of((class, ty, false), namespaces, use_site);
            }
        } else if self.symbols.has_resolved_supertypes() && self.builtin_receiver(class).is_none() {
            // With no index only the built-in levels are read, from the header, so a
            // workspace name keeps exactly the answer it has today.
            // One built-in level that is no enum: its rows are the surface, read by ids as a
            // built-in receiver's are, with its `PROTECTED` members (the reference is in a
            // subclass). Two levels may hide each other's rows, and an enum has more tails: those
            // go through the entry of the name.
            if let Some(ty) = self.local_plain_tail(class) {
                return self.lookup_rows_of((class, ty, false), namespaces, use_site);
            }
        }
        // The entries of the surface are keyed by atom: the paths above read the catalog by ids.
        let key = (class, self.atom_of(use_site));
        match self.inherited_entry(&key, namespaces, use_site) {
            Ok(shape) => InheritedLookup::Member(self.mint_inherited(&key, use_site, shape)),
            Err(answer) => answer,
        }
    }

    /// The entry of `key` that a reference in `namespaces` reads, ready to mint: its kind, its
    /// namespace and its record. The built-in rows of the name are added before its first
    /// symbol is minted ([`Self::probe_builtin`]). A name that the workspace gave reads no
    /// catalog unless the file has built-in state: only a miss reads the members of
    /// `Progress.Lang.Object`. `Err` is the answer when there is nothing to mint: the member
    /// was minted, or it is not reachable, or nothing gave the name.
    fn inherited_entry(
        &mut self,
        key: &(SymbolId, OxablAtom),
        namespaces: &[NamespaceId],
        use_site: &Identifier,
    ) -> Result<(SymbolKind, NamespaceId, Option<MemberRecord>), InheritedLookup> {
        let (class, atom) = (key.0, &key.1);
        let mut probed = false;
        let mut read = false;
        loop {
            let step = match self.cross_file() {
                // The walk created the cross-file state if it found anything at all, so none
                // here means that the chain contributed nothing.
                None if probed => return Err(InheritedLookup::Absent),
                None => LookupStep::ProbeIf(false),
                Some(cf) => match cf.inherited.get(key) {
                    Some(member) if member.symbol.is_some() || probed => {
                        if !namespaces.contains(&member.namespace) {
                            return Err(InheritedLookup::Absent);
                        }
                        match member.symbol {
                            Some(sym) => return Err(InheritedLookup::Member(sym)),
                            // Copied out of the map rather than borrowed across the insert
                            // below, which needs `&mut self.symbols`.
                            None => LookupStep::Mint(
                                member.kind,
                                member.namespace,
                                member.record.clone(),
                            ),
                        }
                    }
                    Some(member) if cf.builtin.is_none() => {
                        if !namespaces.contains(&member.namespace) {
                            return Err(InheritedLookup::Absent);
                        }
                        LookupStep::Mint(member.kind, member.namespace, member.record.clone())
                    }
                    Some(_) => LookupStep::ProbeIf(true),
                    None if !read && !cf.surfaces.is_empty() => LookupStep::Read,
                    None if probed => {
                        // Probed only in the namespaces the reference site is looking in,
                        // so an inaccessible member cannot soften a reference that was
                        // never asking about its namespace. Same gate as the
                        // `namespaces.contains` check above, on the branch where nothing
                        // accessible answered.
                        let inaccessible = namespaces.iter().any(|&ns| {
                            cf.inherited_inaccessible
                                .contains(&(class, ns, atom.clone()))
                        });
                        return Err(if inaccessible {
                            InheritedLookup::Inaccessible
                        } else {
                            InheritedLookup::Absent
                        });
                    }
                    None => LookupStep::ProbeIf(cf.builtin.is_some()),
                },
            };
            match step {
                LookupStep::Mint(kind, namespace, record) => return Ok((kind, namespace, record)),
                LookupStep::Read => {
                    read = true;
                    self.read_surface_name(class, atom);
                }
                // A miss, or a name of a file with built-in state, may be a built-in row: a
                // file with none only reads a name that a member of `Progress.Lang.Object` may
                // be called.
                LookupStep::ProbeIf(sure) => {
                    probed = true;
                    if sure
                        || (is_member_namespace(namespaces)
                            && self
                                .ctx
                                .pools
                                .names
                                .try_get(use_site.name)
                                .is_some_and(may_be_object_member))
                    {
                        self.probe_builtin(class, atom, namespaces, use_site);
                    }
                }
            }
        }
    }

    /// Mint the symbols of the entry of `key`, which has none yet: one for each candidate,
    /// linked as an overload set under the first. Whether the entry is of a workspace level or of
    /// the catalog, a symbol has the declared type, the parameters and the flags of its
    /// candidate.
    fn mint_inherited(
        &mut self,
        key: &(SymbolId, OxablAtom),
        use_site: &Identifier,
        shape: (SymbolKind, NamespaceId, Option<MemberRecord>),
    ) -> SymbolId {
        let (class, atom) = (key.0, &key.1);
        let (kind, namespace, record) = shape;
        // Taken out of the map while the symbols are minted, which needs
        // `&mut self`; the entry is known to exist.
        let candidates = std::mem::take(
            &mut self
                .cross_file_mut()
                .inherited
                .get_mut(key)
                .expect("the entry was read above")
                .candidates,
        );
        let (table_id, table_not_known) = match record {
            Some(_) => self.inherited_buffer_table(class, atom),
            None => (None, false),
        };
        // The declared type goes onto the symbol, exactly as a local
        // declaration's would. For a method, each candidate is its own symbol
        // with its own type and parameter list, linked as an overload set
        // under the nearest one; the type-check pass picks among them.
        let mut minted: SmallVec<[Overload; 8]> = SmallVec::with_capacity(candidates.len());
        for candidate in &candidates {
            let overload = match *candidate {
                InheritedCandidate::Workspace { level, row, flags } => {
                    let shape = (atom, namespace, kind, table_id);
                    Overload::Symbol(self.mint_workspace_row(
                        class,
                        (level, row, flags),
                        shape,
                        use_site,
                    ))
                }
                InheritedCandidate::Builtin { row, .. } => self.row_overload(row),
            };
            if let (Overload::Symbol(sym), true) = (overload, table_not_known) {
                self.symbols.record_not_known(sym);
            }
            minted.push(overload);
        }
        let sym = match minted.first() {
            Some(Overload::Symbol(sym)) => *sym,
            Some(Overload::Row(row)) => {
                let InheritedCandidate::Builtin { flags, .. } = candidates[0] else {
                    unreachable!("a row is the candidate of a built-in row");
                };
                let row = row.member();
                self.mint_builtin_anchor(class, (atom, namespace, kind), use_site, (row, flags))
            }
            None => unreachable!("an inherited member has at least one candidate"),
        };
        self.symbols.record_inherited_set(sym, &minted, class);
        // Put back for the readers of the surface, with the anchor recorded.
        if let Some(member) = self.cross_file_mut().inherited.get_mut(key) {
            member.candidates = candidates;
            member.symbol = Some(sym);
        }
        sym
    }

    /// The symbol of the workspace candidate `(level, row, flags)` of the surface of `class`,
    /// named `atom`: the declared type of the row goes onto it, exactly as a local declaration's
    /// would, and a method gets the parameter list of the row.
    fn mint_workspace_row(
        &mut self,
        class: SymbolId,
        (level, row, flags): (u16, u32, SymbolFlags),
        (atom, namespace, kind, table_id): (&OxablAtom, NamespaceId, SymbolKind, Option<TableId>),
        use_site: &Identifier,
    ) -> SymbolId {
        // The members and the imports are shared: the row is read where it is while the symbol
        // is minted, which needs `&mut self`.
        let (members, file, imports) = {
            let levels = self
                .cross_file()
                .and_then(|cf| cf.surfaces.get(&class))
                .map_or(&[][..], |s| &s.levels[..]);
            assert!(usize::from(level) < levels.len(), "a level of the surface");
            let at = &levels[usize::from(level)];
            (Arc::clone(&at.members), at.file, Arc::clone(&at.imports))
        };
        let member = &members[row as usize];
        let data_type = self.inherited_member_type(&member.ty, &imports, use_site);
        let sym = self.symbols.insert(Symbol {
            data_type,
            flags: flags | SymbolFlags::INHERITED,
            table_id,
            ..Symbol::synthesized(atom.clone(), namespace, kind, identifier_span(use_site))
        });
        if self.ctx.record_sites {
            self.symbols.record_member_file(sym, file);
        }
        if kind == SymbolKind::Function
            && let Some(decls) = &member.params
        {
            let params = crate::signature::call_params(decls, |name| {
                self.class_type_in_imports(name, &imports, use_site)
            });
            self.symbols.record_method_params(sym, params.into());
        }
        sym
    }

    /// The anchor symbol of a built-in member `atom` of `class` whose first candidate is the row
    /// `row`, which [`Self::prepare_row`] prepared: the type and the flags of the row. The symbol
    /// stands for the row; the other rows of the name have no symbol ([`Overload::Row`]).
    fn mint_builtin_anchor(
        &mut self,
        class: SymbolId,
        (atom, namespace, kind): (&OxablAtom, NamespaceId, SymbolKind),
        use_site: &Identifier,
        (row, flags): (BuiltinMemberId, SymbolFlags),
    ) -> SymbolId {
        let data_type = self.symbols.row_type(row, class);
        self.symbols.insert(Symbol {
            data_type,
            flags: flags | SymbolFlags::INHERITED,
            ..Symbol::synthesized(atom.clone(), namespace, kind, identifier_span(use_site))
        })
    }

    /// The row `row` as a set of an entry records it ([`Self::note_row_types`]).
    fn row_overload(&mut self, row: BuiltinMemberId) -> Overload {
        self.note_row_types(row);
        Overload::Row(RowRef::new(row))
    }

    /// Make the built-in state of the file when the row `row`, which a set records, names a class
    /// type: the symbol of that type is a built-in answer of the file, as a type that the file
    /// names is. A file that has the state reads nothing here.
    #[inline]
    fn note_row_types(&mut self, row: BuiltinMemberId) {
        if self.builtin_run().is_some() {
            return;
        }
        let mut names_class = false;
        crate::row_types::row_class_types(row, &mut |_| names_class = true);
        if names_class {
            self.cross_file_mut()
                .builtin
                .get_or_insert_with(BuiltinRun::new);
        }
    }

    /// [`Self::lookup_inherited`] for a receiver that is a built-in type: the rows of the name
    /// in the type, else the members of `Progress.Lang.Object`, read from the catalog. The anchor
    /// is minted at once and the memo of the file keeps it by ids, so a name that the file uses
    /// again is one probe, with no atom.
    fn lookup_builtin_member(
        &mut self,
        (class, ty): (SymbolId, BuiltinTypeId),
        namespaces: &[NamespaceId],
        use_site: &Identifier,
    ) -> InheritedLookup {
        self.lookup_rows_of((class, ty, true), namespaces, use_site)
    }

    /// [`Self::lookup_builtin_member`] of the members of the built-in type `ty` that `class`
    /// reaches: the type itself from outside, or the one built-in level of a class of the file
    /// from its body (`outside` false: its `PROTECTED` members are reached).
    fn lookup_rows_of(
        &mut self,
        at: (SymbolId, BuiltinTypeId, bool),
        namespaces: &[NamespaceId],
        use_site: &Identifier,
    ) -> InheritedLookup {
        self.lookup_rows_with(at, namespaces, use_site).0
    }

    /// [`Self::lookup_rows_of`], with the static bits of the rows of the member it gives
    /// ([`STATIC_ROWS`], [`INSTANCE_ROWS`]).
    fn lookup_rows_with(
        &mut self,
        (class, ty, outside): (SymbolId, BuiltinTypeId, bool),
        namespaces: &[NamespaceId],
        use_site: &Identifier,
    ) -> (InheritedLookup, u8) {
        // No row is a buffer or a table: a record name is not a member name.
        let name = if is_member_namespace(namespaces) {
            self.builtin_name_id(use_site.name)
        } else {
            None
        };
        let Some(name) = name else {
            return (self.builtin_absent(class, namespaces, use_site), 0);
        };
        // The member is one that every file shares: no symbol and no set of the file.
        self.lookup_shared_member((class, ty, name, outside), namespaces, use_site)
    }

    /// [`Self::lookup_rows_with`] of the member `name` of the built-in type `ty` that `class`
    /// reaches, from outside the type (`outside`: `class` is the symbol of the type) or from the
    /// body of a subclass: the member that every file shares ([`SymbolId::builtin_member`]), with
    /// the static bits of its rows. The file notes the id, for its built-in uses, and makes its
    /// built-in state when a row names a class type, as a set of its own did. The receiver of the
    /// set is the type: a row of a plain type never returns the type of its receiver.
    fn lookup_shared_member(
        &mut self,
        (class, ty, name, outside): (SymbolId, BuiltinTypeId, BuiltinNameId, bool),
        namespaces: &[NamespaceId],
        use_site: &Identifier,
    ) -> (InheritedLookup, u8) {
        debug_assert!(!outside || class.as_builtin() == Some(ty));
        let Some((id, set)) = crate::builtin::sets::member_set(ty, name, outside) else {
            return (self.builtin_absent(class, namespaces, use_site), 0);
        };
        if set.rows.is_empty() {
            let hidden = namespaces
                .iter()
                .any(|&ns| set.hidden & crate::builtin::sets::namespace_bit(ns) != 0);
            if hidden {
                return (InheritedLookup::Inaccessible, 0);
            }
            return (self.builtin_absent(class, namespaces, use_site), 0);
        }
        if !namespaces.contains(&set.symbol.namespace) {
            return (InheritedLookup::Absent, 0);
        }
        if set.names_class && self.builtin_run().is_none() {
            self.cross_file_mut()
                .builtin
                .get_or_insert_with(BuiltinRun::new);
        }
        self.symbols.note_builtin_member(id);
        (InheritedLookup::Member(id), set.statics)
    }

    /// The built-in state of the file, if it made one.
    #[inline]
    fn builtin_run(&self) -> Option<&BuiltinRun> {
        self.cross_file.as_deref()?.builtin.as_deref()
    }

    fn builtin_run_mut(&mut self) -> Option<&mut BuiltinRun> {
        self.cross_file.as_deref_mut()?.builtin.as_deref_mut()
    }

    /// The answer for a name that no row of a built-in type reaches: `Inaccessible` when a row
    /// of the name exists and its access hides it from the namespaces of the reference.
    fn builtin_absent(
        &self,
        class: SymbolId,
        namespaces: &[NamespaceId],
        use_site: &Identifier,
    ) -> InheritedLookup {
        let inaccessible = self.cross_file().is_some_and(|cf| {
            !cf.inherited_inaccessible.is_empty() && {
                let atom = self.atom_of(use_site);
                namespaces.iter().any(|&ns| {
                    cf.inherited_inaccessible
                        .contains(&(class, ns, atom.clone()))
                })
            }
        });
        if inaccessible {
            InheritedLookup::Inaccessible
        } else {
            InheritedLookup::Absent
        }
    }

    /// The built-in type that the class symbol `class` is, when the file has made one.
    fn builtin_receiver(&self, class: SymbolId) -> Option<BuiltinTypeId> {
        // A file with no built-in type symbol made no `BuiltinRun`: no side map is read.
        let run = self.cross_file()?.builtin.as_deref()?;
        if let Some(ty) = run.last_receiver(class) {
            return Some(ty);
        }
        let ty = self.symbols.builtin_class(class)?;
        run.keep_receiver(class, ty);
        Some(ty)
    }

    /// The member name id of the name `name` of the program's pool, or `None` when no row of
    /// the catalog has the name. A file with built-in state hashes a name once, whatever the
    /// number of its uses; a file with none hashes it at each use.
    fn builtin_name_id(&mut self, name: oxabl_ast::NameId) -> Option<BuiltinNameId> {
        let pools = &self.ctx.pools;
        let text = pools.names.try_get(name)?;
        let hash = || hash_member_name(text);
        match self
            .cross_file
            .as_deref_mut()
            .and_then(|cf| cf.builtin.as_deref_mut())
        {
            Some(run) => run.name_id(name.index(), pools.names.len(), hash),
            None => hash(),
        }
    }

    /// Add the built-in rows of the name `atom` to the surface of `class`, once, before its
    /// symbol is minted: the rows of the built-in type that `class` is, or of its built-in
    /// ancestors (the tails the walk recorded). Only on a miss, the implicit methods of an
    /// enum and then the members of `Progress.Lang.Object`, which every class and interface
    /// has. A row hidden by a nearer declaration with the same parameter types is dropped.
    fn probe_builtin(
        &mut self,
        class: SymbolId,
        atom: &OxablAtom,
        namespaces: &[NamespaceId],
        use_site: &Identifier,
    ) {
        // A built-in receiver reads its members by ids ([`Self::lookup_inherited`]).
        debug_assert!(self.builtin_receiver(class).is_none());
        // No row is a buffer or a table: a record name is not a member name.
        if !is_member_namespace(namespaces) {
            return;
        }
        // A file with no built-in state has no built-in level. Only the members of
        // `Progress.Lang.Object` can answer for its classes, and a name that none of them is
        // called is no search of the catalog: the common case costs a test of the name.
        let has_run = self.cross_file().is_some_and(|cf| cf.builtin.is_some());
        if !has_run
            && !self
                .ctx
                .pools
                .names
                .try_get(use_site.name)
                .is_some_and(may_be_object_member)
        {
            return;
        }
        self.probe_builtin_rows(class, atom, use_site);
    }

    /// The part of [`Self::probe_builtin`] that reads the catalog.
    #[inline(never)]
    fn probe_builtin_rows(&mut self, class: SymbolId, atom: &OxablAtom, use_site: &Identifier) {
        let catalog = Catalog::shipped();
        let (levels, user_enum): (SmallVec<[BuiltinTypeId; 2]>, bool) = self
            .cross_file()
            .and_then(|cf| cf.builtin.as_deref())
            .and_then(|run| run.tails(class))
            .map_or((SmallVec::new(), false), |t| (t.types.clone(), t.user_enum));
        if levels.is_empty()
            && !user_enum
            && !self
                .ctx
                .pools
                .names
                .try_get(use_site.name)
                .is_some_and(may_be_object_member)
        {
            return;
        }
        // A member that was minted is final, and the rows of a name are added once.
        let entry = self
            .cross_file()
            .and_then(|cf| cf.inherited.get(&(class, atom.clone())))
            .map(|member| (member.symbol.is_some(), member.probed));
        if entry.is_some_and(|(minted, probed)| minted || probed) {
            return;
        }
        // The members of `Progress.Lang.Object` are the last level, read on a miss only: a
        // name that the workspace gave needs no search of the catalog.
        if levels.is_empty() && !user_enum && entry.is_some() {
            return;
        }
        let Some(name) = self.builtin_name_id(use_site.name) else {
            return;
        };
        // The levels are read from outside unless the class is one of this file.
        let outside = self
            .cross_file()
            .is_some_and(|cf| cf.indexed_class_of.contains_key(&class));
        let key = (class, atom.clone());
        let mut found = false;
        for &ty in &levels {
            found |= self.add_builtin_rows(&key, catalog.members_named(ty, name), outside);
        }
        if found || entry.is_some() {
            if let Some(member) = self.cross_file_mut().inherited.get_mut(&key) {
                member.probed = true;
            }
            return;
        }
        let mut tails = (user_enum, false);
        for &ty in &levels {
            let view = catalog.ty(ty);
            tails.0 |= view.kind() == ClassKind::Enum;
            tails.1 |= view.is_flags_enum();
        }
        self.add_builtin_tails(&key, name, tails, outside);
    }

    /// Add the rows of the name `name` that no level of the class of `key` gave, from the tails
    /// that every surface shares: the implicit methods of an enum (`enum_tails` says whether it
    /// is an enum, and whether it is a flags enum) and then the members of
    /// `Progress.Lang.Object`, which every class and interface has.
    fn add_builtin_tails(
        &mut self,
        key: &(SymbolId, OxablAtom),
        name: BuiltinNameId,
        enum_tails: (bool, bool),
        outside: bool,
    ) {
        let catalog = Catalog::shipped();
        let mut found = false;
        if enum_tails.0 {
            found |= self.add_builtin_rows(key, catalog.tail_named(Tail::Enum, name), outside);
        }
        if enum_tails.1 {
            found |= self.add_builtin_rows(key, catalog.tail_named(Tail::FlagsEnum, name), outside);
        }
        let is_class = matches!(
            self.symbols.get(key.0).kind,
            SymbolKind::Class | SymbolKind::Interface
        );
        if !found && is_class {
            self.add_builtin_rows(key, catalog.tail_named(Tail::Object, name), outside);
        }
    }

    /// Add the rows of `rows` to the surface of the class and the name of `key`, those that the
    /// role reaches, and note the others as inaccessible. Whether `rows` had a row.
    ///
    /// The rows of one call are one batch: the surface of a type has hidden each row that
    /// another row of it overrides, so a row is compared only with the candidates the name had
    /// before the batch, which a nearer level gave. The entry of the name is written once.
    fn add_builtin_rows(
        &mut self,
        key: &(SymbolId, OxablAtom),
        rows: crate::builtin::MemberRange<'static>,
        outside: bool,
    ) -> bool {
        let any = !rows.is_empty();
        if let Some((shape, batch)) = self.builtin_batch(key, rows, outside) {
            self.merge_builtin_batch(key, shape, batch);
        }
        any
    }

    /// The candidates that the role reaches among `rows`, and the kind and the namespace of the
    /// entry: those of the first row, as for a workspace level (a row of another kind is not a
    /// candidate of a name that its nearer row made a method).
    fn builtin_batch(
        &mut self,
        key: &(SymbolId, OxablAtom),
        rows: crate::builtin::MemberRange<'static>,
        outside: bool,
    ) -> Option<((SymbolKind, NamespaceId), Candidates)> {
        let catalog = Catalog::shipped();
        let mut batch = Candidates::with_capacity(rows.len() as usize);
        let mut shape: Option<(SymbolKind, NamespaceId)> = None;
        for id in rows {
            let flags = catalog.row_facts(id).flags;
            let Some((kind, namespace)) = row_shape(flags) else {
                continue;
            };
            if outside && flags & member_flags::PROTECTED != 0 {
                self.cross_file_mut().inherited_inaccessible.insert((
                    key.0,
                    namespace,
                    key.1.clone(),
                ));
                continue;
            }
            if shape.is_some_and(|(first, _)| first != kind) {
                continue;
            }
            shape = Some((kind, namespace));
            batch.push(InheritedCandidate::Builtin {
                row: id,
                flags: row_symbol_flags(flags),
            });
        }
        shape.map(|shape| (shape, batch))
    }

    /// Write `batch` into the entry of `key`, hiding each candidate that a candidate of the
    /// entry before the batch has the parameter types of.
    fn merge_builtin_batch(
        &mut self,
        key: &(SymbolId, OxablAtom),
        shape: (SymbolKind, NamespaceId),
        batch: Candidates,
    ) {
        let (kind, namespace) = shape;
        let CrossFileState {
            inherited,
            surfaces,
            ..
        } = self.cross_file_mut();
        let levels = surfaces.get(&key.0).map_or(&[][..], |s| &s.levels[..]);
        match inherited.entry(key.clone()) {
            std::collections::hash_map::Entry::Vacant(entry) => {
                entry.insert(InheritedMember {
                    kind,
                    namespace,
                    candidates: batch,
                    record: None,
                    symbol: None,
                    open: false,
                    probed: true,
                });
            }
            std::collections::hash_map::Entry::Occupied(mut entry) => {
                let existing = entry.get_mut();
                existing.probed = true;
                if existing.kind != kind || kind != SymbolKind::Function {
                    return;
                }
                let nearer = existing.candidates.len();
                'rows: for candidate in batch {
                    let mut unclear = false;
                    for kept in existing.candidates.iter().take(nearer) {
                        match kept.sameness(&candidate, levels) {
                            Sameness::Same => continue 'rows,
                            Sameness::Unclear => unclear = true,
                            Sameness::Different => {}
                        }
                    }
                    existing.open |= unclear;
                    existing.candidates.push(candidate);
                }
            }
        }
    }

    /// The type of an inherited member as the declaring file wrote it, in this
    /// file's symbol space. A class name is read through the declaring file's
    /// imports; a name that does not resolve gives `Unknown`.
    fn inherited_member_type(
        &mut self,
        ty: &MemberType,
        imports: &ImportContext,
        use_site: &Identifier,
    ) -> Option<ResolvedType> {
        match ty {
            MemberType::Portable(ty) => Some(ty.as_resolved().clone()),
            MemberType::Named(name) => Some(self.class_type_in_imports(name, imports, use_site)),
            // `VOID`, or a form naming no type: no type at all.
            MemberType::Untyped => None,
        }
    }

    /// The class a name written under `imports` (another file's) means, as a
    /// type: `Class` when it resolves to a class of this file or of the
    /// workspace, else `Unknown`. A bare name of a file that may import more
    /// than the index read stays `Unknown`.
    fn class_type_in_imports(
        &mut self,
        name: &IndexName,
        imports: &ImportContext,
        use_site: &Identifier,
    ) -> ResolvedType {
        let raw = name.as_written();
        if !raw.contains('.') && imports.has_unseen_imports() {
            return ResolvedType::Unknown;
        }
        match self.search_in_imports((raw, Some(name)), imports, true, identifier_span(use_site)) {
            TypeLookup::Local(class)
            | TypeLookup::Indexed(class)
            | TypeLookup::BuiltinSure(class) => ResolvedType::Class(class),
            TypeLookup::Builtin(_)
            | TypeLookup::Dotnet(_)
            | TypeLookup::External
            | TypeLookup::NotFound
            | TypeLookup::Unusable
            | TypeLookup::Unknowable
            | TypeLookup::NotLooked => ResolvedType::Unknown,
        }
    }

    /// The schema table the inherited buffer `name` reads, so that its fields and
    /// its database dependency resolve as a local buffer's do.
    ///
    /// `None` for a temp-table, and for a name the schema does not know. The
    /// binding is the one [`inherited_records`] gives: the declaring class's
    /// temp-tables hide a schema table, and a class that cannot be read keeps
    /// the table unknown.
    fn inherited_buffer_table(
        &mut self,
        class: SymbolId,
        name: &OxablAtom,
    ) -> (Option<TableId>, bool) {
        if !self.ctx.schema_loaded {
            return (None, false);
        }
        let chain = self.record_chain(class);
        let record = chain.records.iter().find(|r| r.name.as_atom() == name);
        let Some(InheritedBinding::Table(table)) = record.map(|record| &record.binding) else {
            return (None, false);
        };
        let schema = self.ctx.schema;
        let id = schema_table_named(schema, &fold_atom(table));
        let not_known = id.is_none() && schema.is_multi() && could_name_a_table(schema, table);
        (id, not_known)
    }

    /// The records `class` inherits, walked once.
    fn record_chain(&mut self, class: SymbolId) -> Arc<InheritedRecords> {
        if let Some(chain) = self
            .cross_file()
            .and_then(|cf| cf.record_chains.get(&class))
        {
            return Arc::clone(chain);
        }
        let index = self.ctx.index;
        let indexed = self
            .cross_file()
            .and_then(|cf| cf.indexed_class_of.get(&class))
            .cloned();
        let chain = match indexed {
            Some(name) => chain_records(index, None, ChainStart::Class(name)),
            None => {
                let parent = self
                    .symbols
                    .supertypes(class)
                    .and_then(|s| s.inherits.as_ref())
                    .map(|p| p.name.as_written().to_string());
                match parent {
                    Some(raw) => chain_records(
                        index,
                        Some(IndexName::new(&self.symbols.get(class).name)),
                        ChainStart::Parent {
                            imports: self.imports(),
                            raw: &raw,
                        },
                    ),
                    None => InheritedRecords::default(),
                }
            }
        };
        let chain = Arc::new(chain);
        self.cross_file_mut()
            .record_chains
            .insert(class, Arc::clone(&chain));
        chain
    }

    /// Queue the class the supertype name `raw` means, for the walk of `class`.
    ///
    /// `raw` is read through `imports`, the imports of the file that wrote it:
    /// the analysed file for its own header, the declaring file for an indexed
    /// class's. Resolving a parent's parent through the child's imports finds
    /// the wrong class, or none, and the miss would be recorded under a name no
    /// file has.
    ///
    /// A candidate the index answers anything but `NotFound` for is queued, and
    /// the walk records the answer. A name every candidate missed is recorded here
    /// as absent, unless it is the AVM's to supply, or as unknowable when the file
    /// may import more than the index read.
    ///
    /// `superclass` is whether `raw` is on `class`'s `INHERITS` chain. A miss
    /// there, shipped or not, makes the surface opaque.
    fn queue_supertype(
        &mut self,
        class: SymbolId,
        imports: &ImportContext,
        raw: &str,
        superclass: bool,
        queue: &mut SupertypeQueue,
    ) {
        let searched = self.ctx.index_loaded && self.ctx.index_searches_paths;
        let lookup = lookup_supertype_with(imports, raw, searched, |name| {
            self.ctx.index_loaded && !matches!(self.ctx.index.class(name), IndexAnswer::NotFound)
        });
        match lookup {
            // A built-in supertype ends the walk: the flattened surface of the type holds
            // the rest, and the lookup of a name reads it by name.
            SupertypeLookup::Builtin(ty) => {
                self.add_tail(class, ty, superclass);
                return;
            }
            SupertypeLookup::Class(name) => {
                queue.push(Some((name, superclass)));
                return;
            }
            SupertypeLookup::Assembly => {
                self.cross_file_mut().unread_supertypes.insert(class);
                if superclass {
                    self.cross_file_mut().opaque_surfaces.insert(class);
                }
                return;
            }
            SupertypeLookup::Missing {
                root_object,
                shipped,
            } => {
                if !root_object {
                    self.cross_file_mut().unread_supertypes.insert(class);
                }
                // `Progress.Lang.Object` is every class's root, written or not, so
                // naming it hides nothing an unwritten root does not.
                if superclass && !root_object {
                    self.cross_file_mut().opaque_surfaces.insert(class);
                }
                if shipped {
                    return;
                }
            }
        }
        let outcome = if imports.has_unseen_imports() {
            ClassLookup::Unknowable
        } else {
            ClassLookup::Absent
        };
        self.cross_file_mut().incomplete_surfaces.insert(class);
        self.symbols
            .record_class_lookup(&miss_key(imports, raw), outcome);
    }

    /// Record `ty`, a built-in supertype of `class`, as a tail of its surface. A type that does
    /// not give every member it has at run time, or that is generic, leaves the method set of
    /// `class` open and, on its `INHERITS` chain, hides nothing a bare name could mean.
    fn add_tail(&mut self, class: SymbolId, ty: BuiltinTypeId, superclass: bool) {
        let view = Catalog::shipped().ty(ty);
        let cf = self.cross_file_mut();
        let tails = cf
            .builtin
            .get_or_insert_with(BuiltinRun::new)
            .tails_mut(class);
        if !tails.types.contains(&ty) {
            tails.types.push(ty);
        }
        if !view.is_complete() || view.is_generic() {
            cf.unread_supertypes.insert(class);
            if superclass {
                cf.opaque_surfaces.insert(class);
            }
        }
    }

    /// With no index: [`Self::local_builtin_tails`] of `class`, then [`Self::single_plain_tail`].
    /// The answer for the class asked last is kept, so a run of references in the body of one
    /// class reads no table.
    fn local_plain_tail(&mut self, class: SymbolId) -> Option<BuiltinTypeId> {
        if let Some(kept) = self
            .builtin_run()
            .and_then(|run| run.last_plain_tail(class))
        {
            return kept;
        }
        self.local_builtin_tails(class);
        let tail = self.single_plain_tail(class);
        if let Some(run) = self.builtin_run() {
            run.keep_plain_tail(class, tail);
        }
        tail
    }

    /// With no index: the built-in ancestors of the class `class` of this file, from its
    /// header, through the classes of the file that it inherits. A class whose header names
    /// no supertype makes no state.
    fn local_builtin_tails(&mut self, class: SymbolId) {
        let kept = self
            .cross_file()
            .and_then(|cf| cf.builtin.as_deref())
            .is_some_and(|run| run.tails(class).is_some());
        if kept || self.symbols.resolved_supertypes(class).is_empty() {
            return;
        }
        let mut pending: SmallVec<[SymbolId; 4]> = SmallVec::from_elem(class, 1);
        let mut seen: SmallVec<[SymbolId; 4]> = SmallVec::new();
        while let Some(current) = pending.pop() {
            if seen.contains(&current) {
                continue;
            }
            seen.push(current);
            for parent in self.symbols.resolved_supertypes(current).to_vec() {
                let symbol = self.symbols.get(parent);
                let superclass = symbol.kind == SymbolKind::Class;
                if let Some(ty) = self.symbols.builtin_class(parent) {
                    self.add_tail(class, ty, superclass);
                } else if symbol.declaration != NodeId::DUMMY {
                    pending.push(parent);
                }
            }
        }
    }

    /// Read the members named `atom` of the workspace levels of the surface of `class` into the
    /// entry of the name, once for each name: the walk keeps each level as the index gave it, and
    /// only a name that a reference reads is looked up, with a binary search of each level.
    ///
    /// A member the role cannot reach is not an entry. Doing so would resolve a reference that
    /// ABL rejects, and would hand a later access-check rule an already-resolved reference
    /// instead of a violation. The *name* is still worth remembering, under its namespace: a
    /// reference **in that namespace** to it is an inaccessible member rather than an undefined
    /// symbol, and a reference in any other namespace is untouched.
    fn read_surface_name(&mut self, class: SymbolId, atom: &OxablAtom) {
        let Some(cf) = self.cross_file.as_deref_mut() else {
            return;
        };
        let CrossFileState {
            surfaces,
            inherited,
            inherited_inaccessible,
            ..
        } = cf;
        let Some(surface) = surfaces.get(&class) else {
            return;
        };
        // The caller reads a name that has no entry: the entry is made by the first read, before
        // any built-in row of the name is added. A name with no entry is read again, which finds
        // what the first read found and adds nothing new.
        debug_assert!(!inherited.contains_key(&(class, atom.clone())));
        // A file that reads one member through a surface reads a few: the entries take room
        // for them at the first, and do not grow three times on the way.
        if inherited.capacity() == 0 {
            inherited.reserve(ENTRIES_UP_FRONT);
        }
        let hash = crate::index::name_hash(atom);
        for (at, level) in surface.levels.iter().enumerate() {
            let at = u16::try_from(at);
            assert!(at.is_ok(), "a surface has fewer than 2^16 levels");
            let at = at.unwrap_or(u16::MAX);
            for (row, member) in level.members.named_hashed(atom, hash) {
                // A member of a kind with no namespace is skipped by either branch — it has no
                // namespace a reference site could be asking in, so recording it as
                // inaccessible could only soften a reference that was never about it.
                let Some(namespace) = member_namespace(member.kind) else {
                    continue;
                };
                if !member_reachable(member, surface.role) {
                    inherited_inaccessible.insert((class, namespace, atom.clone()));
                    continue;
                }
                let candidate = InheritedCandidate::Workspace {
                    level: at,
                    row,
                    flags: access_flag(member.access)
                        | flag_if(member.is_static, SymbolFlags::STATIC),
                };
                add_inherited(
                    (inherited, &surface.levels),
                    (class, atom.clone()),
                    (member.kind, namespace),
                    candidate,
                    member.record.clone(),
                );
            }
        }
    }

    /// Walk `class`'s member surface once and record what each level contributes
    /// to it.
    ///
    /// Breadth-first outward, so a member declared by a nearer level wins over
    /// the same name farther up — `or_insert` is what implements that, and it is
    /// the reason the queue is FIFO rather than a stack.
    ///
    /// **Two roles, one walk.** Which one applies is a property of the symbol,
    /// not of the call site, so it cannot be got wrong by a caller:
    ///
    /// * a class symbol this file *declares* is walked as a
    ///   [`MemberRole::Subclass`] — its own members are in the scope tree
    ///   already, so the walk starts at its supertypes, and `PROTECTED` is
    ///   reachable;
    /// * a class symbol *synthesized from the index* is walked as a
    ///   [`MemberRole::Outside`] — the walk starts at the class itself so its own
    ///   members are in play, and only `PUBLIC` ones are reachable.
    ///
    /// Sharing the walk is what keeps one memo behind both the unqualified
    /// (`calc-total()` inside a subclass) and qualified (`v-base:calc-total()`)
    /// paths, rather than two that could disagree.
    ///
    /// Termination is a **visited set**, not a depth bound. A class inheriting
    /// itself, directly or around a cycle, is a real shape in broken code, and a
    /// set says exactly what happens (each name is asked about once) where a bound
    /// would only say when we give up. In the subclass role the class's own name
    /// is seeded into it, so `CLASS a INHERITS a` neither recurses nor folds its
    /// own members in as inherited ones.
    ///
    /// Only the *first* call per class does any of this; the rest is a set probe.
    fn walk_member_surface(&mut self, class: SymbolId) {
        if self.cross_file_mut().surfaces.contains_key(&class) {
            return;
        }
        // A built-in type has no levels to walk: its surface is read by name.
        if self.builtin_receiver(class).is_some() {
            self.cross_file_mut()
                .surfaces
                .insert(class, Surface::new(MemberRole::Outside));
            return;
        }
        // Copied out so no borrow of `self` is held across the synthesis below.
        let index = self.ctx.index;
        // The names whose levels were read. A class has few supertypes: a list is cheaper to
        // search than a set is to make.
        let mut visited: SmallVec<[IndexName; 4]> = SmallVec::new();
        // Each name with whether it is on the `INHERITS` chain.
        let mut queue = SupertypeQueue::new();
        // Cloned out rather than borrowed: the `None` arm below reads
        // `self.symbols`, and the loop after it takes `&mut self`.
        let indexed_name = self
            .cross_file()
            .and_then(|cf| cf.indexed_class_of.get(&class))
            .cloned();
        let role = match indexed_name {
            Some(name) => {
                queue.push(Some((name, true)));
                MemberRole::Outside
            }
            None => {
                visited.push(IndexName::new(&self.symbols.get(class).name));
                let authored: Vec<(SupertypeRef, bool)> = self
                    .symbols
                    .supertypes(class)
                    .map(|supers| {
                        let inherits = supers.inherits.iter().map(|s| (s.clone(), true));
                        let implements = supers.implements.iter().map(|s| (s.clone(), false));
                        inherits.chain(implements).collect()
                    })
                    .unwrap_or_default();
                let imports = self.imports();
                for (parent, superclass) in authored {
                    self.queue_supertype(
                        class,
                        &imports,
                        parent.name.as_written(),
                        superclass,
                        &mut queue,
                    );
                }
                MemberRole::Subclass
            }
        };

        self.cross_file_mut()
            .surfaces
            .insert(class, Surface::new(role));
        // Whether a level of the workspace answered: then the built-in levels are not the
        // whole surface past the class's own body.
        let mut workspace_level = false;
        // The names on the `INHERITS` chain: one that comes back is a cycle.
        let mut chain: SmallVec<[IndexName; 4]> = SmallVec::new();
        if role == MemberRole::Subclass {
            chain.push(IndexName::new(&self.symbols.get(class).name));
        }
        // FIFO: a taken slot is `None`. Each supertype name is queued once for each level that
        // names it, so the queue holds at most the edges of the graph.
        let mut next = 0;
        while let Some(slot) = queue.get_mut(next) {
            next += 1;
            let Some((name, superclass)) = slot.take() else {
                continue;
            };
            if superclass {
                if chain.contains(&name) {
                    self.cross_file_mut().cyclic_classes.insert(class);
                } else {
                    chain.push(name.clone());
                }
            }
            if visited.contains(&name) {
                continue;
            }
            visited.push(name.clone());
            // The answer is recorded before it is acted on, on every arm. It is
            // pure bookkeeping — no pass or rule branches on it — but it is the
            // *only* record that this lookup happened: a supertype that resolved
            // mints no symbol of its own (its members do), so without this the
            // absent-parent case looks exactly like a parent that resolved and
            // contributed nothing. The analyze envelope's dependency-state
            // section is what reads it.
            let (declaring, imports) = match index.class(&name) {
                IndexAnswer::Found(descriptor) => {
                    workspace_level = true;
                    self.symbols
                        .record_class_lookup(name.as_atom(), ClassLookup::Linked(descriptor.file));
                    // An interface's methods contribute exactly as a superclass's
                    // do, so the walk does not branch on `descriptor.kind`.
                    let inherits = descriptor.inherits.iter().map(|s| (s, superclass));
                    let implements = descriptor.implements.iter().map(|s| (s, false));
                    for (supertype, on_chain) in inherits.chain(implements) {
                        self.queue_supertype(
                            class,
                            &descriptor.imports,
                            supertype.as_written(),
                            on_chain,
                            &mut queue,
                        );
                    }
                    // An `ENUM` of the workspace has the implicit methods of an enum.
                    if descriptor.kind == ClassKind::Enum
                        && let Some(base) = Catalog::shipped().type_named("Progress.Lang", "Enum")
                    {
                        let cf = self.cross_file_mut();
                        let tails = cf
                            .builtin
                            .get_or_insert_with(BuiltinRun::new)
                            .tails_mut(class);
                        tails.user_enum = true;
                        if !tails.types.contains(&base) {
                            tails.types.push(base);
                        }
                    }
                    if !descriptor.members_complete {
                        self.cross_file_mut().partial_surfaces.insert(class);
                    }
                    (descriptor.file, Arc::clone(&descriptor.imports))
                }
                // A supertype no file on the paths declares, or one that cannot
                // be known statically, contributes nothing — and no diagnostic:
                // the unresolved name is recorded on the class symbol, and
                // reporting it is a rule's decision, not this pass's.
                // A shipped class is not the workspace's to supply, so its miss
                // is no gap in it either.
                IndexAnswer::NotFound => {
                    self.cross_file_mut().unread_supertypes.insert(class);
                    if superclass {
                        self.cross_file_mut().opaque_surfaces.insert(class);
                    }
                    if !is_system_namespace(name.as_atom()) {
                        self.cross_file_mut().incomplete_surfaces.insert(class);
                        self.symbols
                            .record_class_lookup(name.as_atom(), ClassLookup::Absent);
                    }
                    continue;
                }
                // A supertype whose file was located and will not parse
                // contributes no members either, but it is recorded as its own
                // outcome: the envelope is where a reader finds out why a member
                // did not resolve, and this one is oxabl's gap rather than a
                // missing file.
                IndexAnswer::Unusable => {
                    let cf = self.cross_file_mut();
                    cf.unread_supertypes.insert(class);
                    cf.incomplete_surfaces.insert(class);
                    if superclass {
                        cf.opaque_surfaces.insert(class);
                    }
                    self.symbols
                        .record_class_lookup(name.as_atom(), ClassLookup::Unusable);
                    if let Located::In(file) = index.located(LocateKind::Class, &name) {
                        self.symbols
                            .record_unusable_class_file(name.as_atom(), file);
                    }
                    continue;
                }
                IndexAnswer::Unknowable => {
                    let cf = self.cross_file_mut();
                    cf.unread_supertypes.insert(class);
                    cf.incomplete_surfaces.insert(class);
                    if superclass {
                        cf.opaque_surfaces.insert(class);
                    }
                    self.symbols
                        .record_class_lookup(name.as_atom(), ClassLookup::Unknowable);
                    continue;
                }
            };
            match index.class_members(&name) {
                // The level is kept as the index gave it: a name is read from it when a reference
                // names it ([`Self::read_surface_name`]), and no member is copied.
                IndexAnswer::Found(members) => {
                    let surface = self.cross_file_mut().surfaces.get_mut(&class);
                    assert!(
                        surface.is_some(),
                        "the walk recorded the surface of the class"
                    );
                    if let Some(surface) = surface {
                        debug_assert!(surface.role == role, "one role for each class");
                        surface.levels.push(SurfaceLevel {
                            members,
                            file: declaring,
                            imports,
                        });
                    }
                }
                IndexAnswer::NotFound | IndexAnswer::Unusable | IndexAnswer::Unknowable => {
                    self.cross_file_mut().unread_supertypes.insert(class);
                    if superclass {
                        self.cross_file_mut().opaque_surfaces.insert(class);
                    }
                }
            }
        }
        // A class that has built-in levels keeps whether a level of the workspace answered too.
        if workspace_level
            && let Some(tails) = self
                .builtin_run_mut()
                .and_then(|run| run.tails_if_any_mut(class))
        {
            tails.workspace = true;
        }
    }

    /// The schema table that `atom` names, written plain or with its database
    /// in front, and the atom of the plain name.
    fn schema_table_of(&self, atom: &OxablAtom) -> Option<(TableId, OxablAtom)> {
        let schema = self.ctx.schema;
        if let Some(tid) = schema.table_id(atom) {
            return Some((tid, atom.clone()));
        }
        let plain = fold_atom(strip_db_qualifier(atom)?);
        Some((schema.table_id(&plain)?, plain))
    }

    /// Return the synthesized default-buffer symbol for schema table `tid`,
    /// minting one on first use. Same synthetic conventions as
    /// [`Self::synth_field_symbol`]; the symbol carries the `table_id` link
    /// so field accesses through it resolve against the schema.
    fn synth_table_buffer_symbol(
        &mut self,
        tid: TableId,
        table_atom: &OxablAtom,
        use_site: &Identifier,
    ) -> SymbolId {
        self.note_written_table(tid, use_site.span);
        self.synth_table_buffer_symbol_at(tid, table_atom, identifier_span(use_site))
    }

    fn synth_table_buffer_symbol_at(
        &mut self,
        tid: TableId,
        table_atom: &OxablAtom,
        span: VirtualSpan,
    ) -> SymbolId {
        if let Some(sym) = self.synth_buffers.get(&tid) {
            return *sym;
        }
        // The table's own name, not an abbreviation the use site wrote.
        let table_atom = self
            .ctx
            .schema
            .get_by_id(tid)
            .map_or(table_atom, |t| &t.name);
        let sym = self.symbols.insert(Symbol {
            // The one deviation from the convention, and the reason this helper
            // exists: the link is what makes field accesses through the default
            // buffer resolve against the schema.
            table_id: Some(tid),
            ..Symbol::synthesized(
                table_atom.clone(),
                NamespaceId::Buffers,
                SymbolKind::Buffer,
                span,
            )
        });
        self.synth_buffers.insert(tid, sym);
        sym
    }

    /// The child scope of `parent` that the declare pass made with
    /// `owner_node == owner && kind == kind`. Returns `None` if no such scope
    /// exists (error recovery, skipped body).
    fn find_child_scope(&self, parent: ScopeId, owner: NodeId, kind: ScopeKind) -> Option<ScopeId> {
        self.tree.child(parent, owner, kind)
    }

    /// Count a read or a write of `sym`, in the symbol itself: the resolve pass is the only
    /// writer of the counts, and a second pass over the same table starts them at zero
    /// ([`SymbolTable::reset_counts`]), so the pass stays idempotent.
    ///
    /// The symbol of a built-in type is shared by every file and keeps no count: no reader asks
    /// for the count of a type.
    #[inline]
    fn bump_count(&mut self, sym: SymbolId, mode: AccessMode) {
        // A system handle and a built-in type are shared by every file: their counts are not
        // kept.
        let Some(symbol) = self.symbols.arena_mut(sym) else {
            assert!(
                (sym.raw() as usize) < self.symbols.len()
                    || sym.as_builtin().is_some()
                    || sym.as_builtin_member().is_some(),
                "a symbol of the table"
            );
            return;
        };
        match mode {
            AccessMode::Read => symbol.read_count += 1,
            AccessMode::Write => symbol.write_count += 1,
            AccessMode::ReadWrite => {
                symbol.read_count += 1;
                symbol.write_count += 1;
            }
        }
    }

    /// Note a reference to `sym` occurring in `scope`, for the
    /// `block-var-used-outside` analysis (LINT0005). Only block-hoisted
    /// variables (those recorded in `SymbolTable::block_defined`) are tracked;
    /// a reference whose `scope` is not lexically within the defining block is
    /// recorded as a read and/or write "outside" that block.
    fn note_block_var_use(&mut self, sym: SymbolId, scope: ScopeId, mode: AccessMode) {
        // Callers gate on `self.track_block_vars`, so this only runs when the
        // file hoisted at least one variable out of a block.
        let Some(block) = self.symbols.block_defined_scope(sym) else {
            return;
        };
        // Inside the defining block (or a nested descendant of it) is safe.
        if self.tree.ancestors(scope).any(|a| a == block) {
            return;
        }
        let entry = self.block_var_outside.entry(sym).or_insert((false, false));
        match mode {
            AccessMode::Read => entry.0 = true,
            AccessMode::Write => entry.1 = true,
            AccessMode::ReadWrite => {
                entry.0 = true;
                entry.1 = true;
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

/// The named buffer that `db.name` reads: a buffer for a table of a database. With two or
/// more databases, `db` must name the database of that table. A buffer that has the name of
/// its table stays with the table: the qualified name can bind the default buffer.
fn qualified_buffer(
    schema: &oxabl_schema::Schema,
    (tree, symbols): (&ScopeTree, &SymbolTable),
    (db, name): (&str, &str),
    scope: ScopeId,
) -> Option<(SymbolId, TableId)> {
    let folded = tree.names().lookup(name)?;
    let buffer = tree.resolve(scope, NamespaceId::Buffers, folded)?;
    let symbol = symbols.get(buffer);
    let table = symbol.table_id?;
    if schema
        .get_by_id(table)
        .is_none_or(|row| row.name == symbol.name)
    {
        return None;
    }
    if schema.is_multi() && schema.database_named(&fold_atom(db))? != table.database() {
        return None;
    }
    Some((buffer, table))
}

/// The named buffer of a record name that is written `database.buffer`.
#[inline(never)]
fn qualified_record(
    schema: &oxabl_schema::Schema,
    declared: (&ScopeTree, &SymbolTable),
    written: &str,
    scope: ScopeId,
) -> Option<SymbolId> {
    let (db, name) = written.split_once('.')?;
    Some(qualified_buffer(schema, declared, (db, name), scope)?.0)
}

/// Case-insensitive lookup of an already folded table name, or of its
/// unique leading abbreviation, in the application schema and the built-in
/// metaschema. A database qualifier is stripped as [`strip_db_qualifier`] says.
fn schema_table_named(schema: &oxabl_schema::Schema, atom: &OxablAtom) -> Option<TableId> {
    if schema.is_multi() {
        return certain_table(schema, atom);
    }
    schema.resolve_table_with_metaschema(atom).or_else(|| {
        let bare = strip_db_qualifier(atom)?;
        schema.resolve_table_with_metaschema(&fold_atom(bare))
    })
}

/// What a record name of a schema of two or more databases is to the walk.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum MultiTable {
    One(TableId),
    /// No finding may rest on the name or on a field read through it.
    NotKnown,
    /// No database holds it, and none could.
    Absent,
}

/// Strip a leading database qualifier from a dotted table name, returning the
/// bare table name — `dictdb._file` → `_file`, `sports.Customer` → `Customer`.
///
/// ABL lets any table be qualified with the logical name of the database it
/// lives in, and the record-phrase parser fuses that into a single dotted
/// identifier. oxabl keys its schema on the table name alone, so the
/// qualifier is dropped rather than matched: with no model of which databases
/// are connected there is nothing to match it against, and the alternative —
/// refusing every qualified reference — is the false positive this exists to
/// remove.
///
/// Returns `None` for anything that is not exactly two non-empty parts, so a
/// bare name and a longer chain both fall through to the caller's own answer.
fn strip_db_qualifier(name: &str) -> Option<&str> {
    let (db, table) = name.split_once('.')?;
    if db.is_empty() || table.is_empty() || table.contains('.') {
        return None;
    }
    Some(table)
}

/// The range of the next name of `tokens`, `db.table` as one.
fn next_name(
    tokens: &mut std::iter::Peekable<impl Iterator<Item = oxabl_lexer::Token>>,
    text: &str,
) -> Option<std::ops::Range<usize>> {
    let starts_name =
        |at: u32| text[at as usize..].starts_with(|c: char| c.is_alphabetic() || c == '_');
    let first = tokens.next_if(|t| starts_name(t.start))?;
    let mut end = first.end;
    while tokens
        .peek()
        .is_some_and(|t| t.kind == oxabl_lexer::Kind::Period && t.start == end)
        && text
            .get(end as usize + 1..)
            .is_some_and(|rest| !leading_name(rest).is_empty())
    {
        tokens.next();
        end = tokens.next()?.end;
    }
    Some(first.start as usize..end as usize)
}

/// A byte count within the source, which the lexer holds to `u32`.
fn byte_count(bytes: usize) -> u32 {
    u32::try_from(bytes).unwrap_or(u32::MAX)
}

/// The name that `text` starts with, or nothing.
fn leading_name(text: &str) -> &str {
    if !text.starts_with(|c: char| c.is_alphabetic() || c == '_') {
        return "";
    }
    let end = text
        .find(|c: char| !(c.is_alphanumeric() || "_-#$%&".contains(c)))
        .unwrap_or(text.len());
    &text[..end]
}

/// Whether the word before `span` makes the word at it the name of a widget or
/// an object, as in `WITH FRAME customer` and `DEFINE BROWSE b QUERY customer`.
fn follows_object_keyword(source: &str, span: Span) -> bool {
    let before = source
        .get(..span.start as usize)
        .unwrap_or_default()
        .trim_end();
    let word = before
        .rsplit(|c: char| !(c.is_alphanumeric() || c == '-' || c == '_'))
        .next()
        .unwrap_or_default();
    ["frame", "query", "browse", "stream"]
        .iter()
        .any(|keyword| word.eq_ignore_ascii_case(keyword))
}

/// The plain identifiers in `span` of `source`, up to a `:` or `.` that opens
/// a block or ends the statement, minus those right after a `.`, `:` or `::`,
/// so `customer.name` gives `customer` and `hbuf::name` gives `hbuf`.
///
/// For text the parser passes over: a `DEFINE FRAME` body, and the record
/// phrases of a `FOR EACH` join, a `FIND ... OF` or a `CAN-FIND ... OF` that
/// the AST does not keep. Callers pass the narrowest span they can, since
/// lexing here costs as much per token as the file's own lexing.
fn unmodelled_names(source: &str, span: Span) -> Vec<(&str, Span)> {
    let Some(text) = source.get(span.start as usize..span.end as usize) else {
        return Vec::new();
    };
    if opens_with_end(text) {
        return Vec::new();
    }
    let tokens = oxabl_lexer::Lexer::new(text).peekable();
    header_names(tokens, text, span.start, RecordNames::Bare)
}

/// How [`header_names`] reads `a.b`.
#[derive(Clone, Copy)]
enum RecordNames {
    /// `a` alone: `b` is a field or an attribute.
    Bare,
    /// `db.table` where a record stands: after `EACH`, `FIRST`, `LAST`, `NEXT`,
    /// `PREV`, `OF`, `PRESELECT` or a comma outside parentheses. Holds the
    /// kind of the token before the text.
    Qualified(Option<oxabl_lexer::Kind>),
}

/// Whether the first token of `text` is a `:` or `.` that [`header_names`]
/// stops at, so no name follows. Saves lexing the common `FOR EACH t:` and
/// `FIND t.` tails.
fn opens_with_end(text: &str) -> bool {
    let is_space = |b: &u8| matches!(b, b' ' | b'\t' | b'\r' | b'\n');
    let mut rest = text.as_bytes().iter().skip_while(|b| is_space(b));
    matches!(rest.next(), Some(b':' | b'.')) && rest.next().is_none_or(is_space)
}

/// [`unmodelled_names`] over the rest of `tokens`, lexed from `text`, which
/// starts at `base` in the buffer.
fn header_names<'s>(
    mut tokens: std::iter::Peekable<oxabl_lexer::Lexer<'_>>,
    text: &'s str,
    base: u32,
    records: RecordNames,
) -> Vec<(&'s str, Span)> {
    use oxabl_lexer::Kind;
    let mut names: Vec<(&str, Span)> = Vec::new();
    let mut previous: Option<(Kind, u32)> = None;
    let mut depth = 0u32;
    // Whether the last name stands where a record does, so a `.name` belongs to it.
    let mut open_record = false;
    while let Some(token) = tokens.next() {
        if token.kind == Kind::Eof {
            break;
        }
        if matches!(token.kind, Kind::Colon | Kind::Period)
            && !tokens
                .peek()
                .is_some_and(|next| next.start == token.end && next.kind != Kind::Eof)
        {
            break;
        }
        let after_qualifier = previous.is_some_and(|(kind, end)| {
            end == token.start && matches!(kind, Kind::Colon | Kind::DoubleColon | Kind::Period)
        });
        if token.kind == Kind::Identifier && !after_qualifier {
            open_record = match records {
                RecordNames::Bare => false,
                RecordNames::Qualified(before) => match previous.map(|(kind, _)| kind).or(before) {
                    Some(Kind::Comma) => depth == 0,
                    Some(kind) => matches!(
                        kind,
                        Kind::Each
                            | Kind::First
                            | Kind::Last
                            | Kind::Next
                            | Kind::Prev
                            | Kind::Of
                            | Kind::Preselect
                    ),
                    None => false,
                },
            };
            names.push((
                token.slice(text),
                Span {
                    start: base + token.start,
                    end: base + token.end,
                },
            ));
        } else if open_record && after_qualifier && token.slice(text).starts_with(is_name_start) {
            open_record = false;
            if let Some((name, span)) = names.last_mut() {
                *name = &text[(span.start - base) as usize..token.end as usize];
                span.end = base + token.end;
            }
        } else if token.kind != Kind::Period {
            open_record = false;
        }
        match token.kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen => depth = depth.saturating_sub(1),
            _ => {}
        }
        previous = Some((token.kind, token.end));
    }
    names
}

fn is_name_start(c: char) -> bool {
    c.is_alphabetic() || c == '_'
}

/// The part of `span` from `start` on, or an empty span when `start` is past it.
fn after(span: Span, start: u32) -> Span {
    Span {
        start: start.clamp(span.start, span.end),
        end: span.end,
    }
}

/// The place of the name that `expr` is: its span can also hold the `INPUT`,
/// the frame and the parentheses written around a name.
fn name_span(expr: &Expression) -> Span {
    match &expr.kind {
        ExpressionKind::Identifier(id) => id.span,
        _ => expr.span,
    }
}

fn identifier_span(id: &Identifier) -> VirtualSpan {
    VirtualSpan::new(id.span.start, id.span.end)
}

/// A name inside an unmodelled statement that may be a class.
struct ClassShapedRun {
    /// The name's byte range in the statement text, dots included.
    name: std::ops::Range<usize>,
    /// `NEW name(` or a type argument of one, which is a class and nothing
    /// else, rather than a `name:` receiver, which may be a handle or a table
    /// field.
    is_constructor: bool,
}

/// The end of the `a.b.C` name that starts at `tokens[from]`, and the index of
/// the token after it. Identifiers joined by byte-adjacent periods lex as a
/// dotted name.
fn dotted_run_end(text: &str, tokens: &[oxabl_lexer::Token], from: usize) -> (u32, usize) {
    use oxabl_lexer::Kind;
    let mut end = tokens[from].end;
    let mut next = from + 1;
    while next + 1 < tokens.len()
        && tokens[next].kind == Kind::Period
        && tokens[next].start == end
        && tokens[next + 1].start == tokens[next].end
        && tokens[next + 1]
            .slice(text)
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-'))
    {
        end = tokens[next + 1].end;
        next += 2;
    }
    (end, next)
}

/// The class names written as the type arguments of the generic constructor
/// call whose `NEW` is `tokens[new]`, and the index after its closing `>`.
/// `None` when the name after `NEW` takes no type arguments or no `(` follows
/// them. Arguments that are not identifiers, such as `INT64`, name no class.
fn generic_new_arguments(
    text: &str,
    tokens: &[oxabl_lexer::Token],
    new: usize,
) -> Option<(Vec<std::ops::Range<usize>>, usize)> {
    use oxabl_lexer::Kind;
    let first = new + 1;
    if !matches!(tokens.get(first)?.kind, Kind::Identifier | Kind::Progress) {
        return None;
    }
    let (_, mut next) = dotted_run_end(text, tokens, first);
    if tokens.get(next)?.kind != Kind::LessThan {
        return None;
    }
    let mut depth = 0usize;
    let mut arguments = Vec::new();
    while let Some(token) = tokens.get(next) {
        match token.kind {
            Kind::LessThan => depth += 1,
            Kind::GreaterThan => {
                depth -= 1;
                if depth == 0 {
                    next += 1;
                    break;
                }
            }
            Kind::Identifier if tokens[next - 1].kind != Kind::Period => {
                let (end, after) = dotted_run_end(text, tokens, next);
                arguments.push(token.start as usize..end as usize);
                next = after;
                continue;
            }
            _ => {}
        }
        next += 1;
    }
    (depth == 0 && tokens.get(next)?.kind == Kind::LeftParen).then_some((arguments, next))
}

/// Whether the `:` at `tokens[colon]` opens a member access or a method call
/// (`receiver:member`), rather than ending a block header (`FOR EACH ... BY
/// field:`), a block label (`lbl: DO:`), or a literal suffix (`"x":U`).
///
/// A block header's colon is the last token of the header, so there is no
/// member after it. A label's colon is followed by the block statement, on the
/// same line or the next. A member name starts with a letter or `_`; it may be
/// an ABL keyword, and it may follow the colon on a later line.
fn colon_starts_member(text: &str, tokens: &[oxabl_lexer::Token], colon: usize) -> bool {
    use oxabl_lexer::Kind;
    let Some(colon_token) = tokens.get(colon) else {
        return false;
    };
    if colon_token.kind != Kind::Colon {
        return false;
    }
    let mut next = colon + 1;
    while tokens.get(next).is_some_and(|t| t.kind == Kind::Comment) {
        next += 1;
    }
    let Some(member) = tokens.get(next) else {
        return false;
    };
    if member.kind == Kind::Eof {
        return false;
    }
    let starts_name = member
        .slice(text)
        .bytes()
        .next()
        .is_some_and(|b| b.is_ascii_alphabetic() || b == b'_');
    if !starts_name {
        return false;
    }
    // A label's block statement follows with a gap; a member call touches the
    // colon (`lbl: DO:` against `MyClass:Do()`).
    !(member.start > colon_token.end
        && matches!(member.kind, Kind::Do | Kind::KwFor | Kind::Repeat))
}

/// The `NEW name(...)` constructors and `name:` member-access receivers in the
/// text of one statement, and the class names a generic constructor takes as
/// type arguments. Only a name the lexer reads as an identifier is offered: a
/// system handle such as `SESSION` is a keyword and never is.
fn class_shaped_runs(text: &str) -> Vec<ClassShapedRun> {
    use oxabl_lexer::{Kind, tokenize};
    let tokens = tokenize(text);
    let mut runs = Vec::new();
    let mut i = 0;
    while i < tokens.len() {
        if tokens[i].kind == Kind::New
            && let Some((arguments, after)) = generic_new_arguments(text, &tokens, i)
        {
            // The class being constructed is offered like `NEW name(`, unless
            // it is in the `Progress` namespace, which is never a workspace's.
            if tokens[i + 1].kind == Kind::Identifier {
                let (end, _) = dotted_run_end(text, &tokens, i + 1);
                runs.push(ClassShapedRun {
                    name: tokens[i + 1].start as usize..end as usize,
                    is_constructor: true,
                });
            }
            runs.extend(arguments.into_iter().map(|name| ClassShapedRun {
                name,
                is_constructor: true,
            }));
            i = after;
            continue;
        }
        if tokens[i].kind != Kind::Identifier {
            i += 1;
            continue;
        }
        let start = tokens[i].start;
        let (end, next) = dotted_run_end(text, &tokens, i);
        let after_member = i > 0
            && matches!(tokens[i - 1].kind, Kind::Colon | Kind::Period)
            && tokens[i - 1].end == start;
        // `dir/name:attr` is a path segment, such as a frame named by a path.
        let in_path = i > 1
            && tokens[i - 1].kind == Kind::Slash
            && tokens[i - 1].end == start
            && tokens[i - 2].end == tokens[i - 1].start;
        let after_new = i > 0 && tokens[i - 1].kind == Kind::New;
        let is_receiver = tokens
            .get(next)
            .is_some_and(|t| t.kind == Kind::Colon && t.start == end)
            && colon_starts_member(text, &tokens, next);
        let is_constructor =
            after_new && tokens.get(next).is_some_and(|t| t.kind == Kind::LeftParen);
        if !after_member && !in_path && (is_constructor || is_receiver) {
            runs.push(ClassShapedRun {
                name: start as usize..end as usize,
                is_constructor,
            });
        }
        i = next;
    }
    runs
}

/// The name an identifier or a `pkg.sub.Name` field-access chain spells, which
/// is how the parser shapes a type name in expression position. `None` for any
/// other expression.
///
/// The parts are gathered first, so the name is one allocation of its length.
fn dotted_name(expr: &Expression, pools: &AstPools) -> Option<String> {
    let mut parts: SmallVec<[&str; 8]> = SmallVec::new();
    let mut at = expr;
    // The parser holds at most 4,096 operators in a chain (`Parser::MAX_CHAIN`): one part more.
    const MAX_PARTS: u32 = 4_097;
    for _ in 0..MAX_PARTS {
        match &at.kind {
            ExpressionKind::Identifier(id) => {
                parts.push(pools.ident(*id));
                let len = parts.iter().map(|part| part.len() + 1).sum::<usize>() - 1;
                let mut name = String::with_capacity(len);
                for (index, part) in parts.iter().rev().enumerate() {
                    if index > 0 {
                        name.push('.');
                    }
                    name.push_str(part);
                }
                debug_assert_eq!(name.len(), len);
                return Some(name);
            }
            ExpressionKind::FieldAccess { qualifier, field } => {
                parts.push(pools.ident(*field));
                at = pools.expr(*qualifier);
            }
            _ => return None,
        }
    }
    None
}

/// Whether `word` is an aggregate of `DISPLAY` and `ACCUMULATE`, in any
/// spelling that the lexer knows.
fn is_aggregate_word(word: &str) -> bool {
    use oxabl_lexer::Kind;
    let kind = oxabl_lexer::Lexer::new(word).next().map(|token| token.kind);
    matches!(
        kind,
        Some(
            Kind::Average
                | Kind::Count
                | Kind::Maximum
                | Kind::Minimum
                | Kind::Total
                | Kind::SubAverage
                | Kind::SubCount
                | Kind::SubMaximum
                | Kind::SubMinimum
                | Kind::SubTotal
        )
    )
}

/// Whether a type name the parser carries as a class is a built-in ABL type it
/// has no keyword for: `WIDGET-HANDLE` (abbreviable to `WIDGET-H`),
/// `COMPONENT-HANDLE`, and the external-procedure parameter types. None of these is ever a class, so asking
/// the index about one would report a missing class nobody named.
fn is_builtin_type_name(name: &str) -> bool {
    const WIDGET_HANDLE: &str = "widget-handle";
    const OTHER_TYPES: [&str; 9] = [
        "component-handle",
        "byte",
        "short",
        "long",
        "float",
        "double",
        "unsigned-byte",
        "unsigned-short",
        "unsigned-long",
    ];
    (name.len() >= "widget-h".len()
        && name.len() <= WIDGET_HANDLE.len()
        && WIDGET_HANDLE[..name.len()].eq_ignore_ascii_case(name))
        || OTHER_TYPES.iter().any(|t| t.eq_ignore_ascii_case(name))
}

/// Whether a type name the parser reads as a class may not name a class: an
/// abbreviation of a type keyword that the lexer has no entry for (`cha`), or
/// the `NO-UNDO` of a declaration whose type is not typed yet.
///
/// Only the types ABL lets one abbreviate are matched, from their minimum
/// abbreviation up (`WIDGET` stands for `WIDGET-HANDLE`). `Hand` and `Long` are
/// ordinary class names, and so is a keyword. Only a miss is judged by this: a
/// class the workspace does supply is a class.
fn could_be_builtin_type(name: &str) -> bool {
    const ABBREVIABLE: [(&str, &str); 5] = [
        ("cha", "character"),
        ("int", "integer"),
        ("dec", "decimal"),
        ("log", "logical"),
        ("widget", "widget-handle"),
    ];
    if name.contains('.') {
        return false;
    }
    ABBREVIABLE.iter().any(|(min, full)| {
        name.len() >= min.len()
            && name.len() <= full.len()
            && full[..name.len()].eq_ignore_ascii_case(name)
    }) || name.eq_ignore_ascii_case("no-undo")
}

/// The folded names the source writes straight after a keyword that introduces a
/// query, frame, buffer, temp-table, dataset or widget. Scanned from the tokens,
/// so a keyword inside a comment or a string does not count. `tokens` are the
/// tokens of the context; the source is lexed only when they are not the
/// tokens of `source`.
fn names_after_widget_keywords(
    source: &str,
    tokens: &[oxabl_lexer::Token],
) -> FxHashSet<OxablAtom> {
    use oxabl_lexer::Kind;
    let lexed;
    let tokens = if tokens
        .last()
        .is_some_and(|t| t.kind == Kind::Eof && t.end as usize == source.len())
    {
        tokens
    } else {
        lexed = oxabl_lexer::tokenize(source);
        &lexed
    };
    let mut names = FxHashSet::default();
    for pair in tokens.windows(2) {
        let [keyword, name] = pair else { continue };
        let introduces = match keyword.kind {
            Kind::TempTable
            | Kind::Buffer
            | Kind::Query
            | Kind::Frame
            | Kind::Dataset
            | Kind::DataSource
            | Kind::Browse
            | Kind::Rectangle => true,
            _ => source.get(keyword.range()).is_some_and(|text| {
                ["button", "image", "menu", "sub-menu"]
                    .iter()
                    .any(|word| word.eq_ignore_ascii_case(text))
            }),
        };
        if !introduces {
            continue;
        }
        if let Some(text) = source.get(name.range())
            && text.starts_with(|c: char| c.is_alphabetic() || c == '_')
        {
            names.insert(fold_atom(text));
        }
    }
    names
}

/// The operand a pseudo-function assigns through, and how the assignment
/// accesses it: `(argument index, access)`.
///
/// `PUT-BYTE(m, 1) = 65` only stores into `m`; `SUBSTRING(s, 1, 2) = "ab"` keeps
/// the rest of `s`, so it reads and writes. `None` for a name that is not an
/// assignable pseudo-function.
fn pseudo_function_target(name: &str) -> Option<(usize, AccessMode)> {
    const WRITE: &[&str] = &[
        "fix-codepage",
        "set-size",
        "set-byte-order",
        "set-pointer-value",
        "put-bits",
        "put-byte",
        "put-bytes",
        "put-double",
        "put-float",
        "put-int64",
        "put-long",
        "put-short",
        "put-string",
        "put-unsigned-long",
        "put-unsigned-short",
    ];
    const READ_WRITE: &[&str] = &["substring", "substr", "overlay", "length", "extent", "raw"];
    let is = |names: &[&str]| names.iter().any(|f| name.eq_ignore_ascii_case(f));
    if is(WRITE) {
        Some((0, AccessMode::Write))
    } else if is(READ_WRITE) {
        Some((0, AccessMode::ReadWrite))
    } else if name.eq_ignore_ascii_case("entry") {
        Some((1, AccessMode::ReadWrite))
    } else {
        None
    }
}

/// `DYNAMIC-NEXT-VALUE` and `DYNAMIC-CURRENT-VALUE`: the two functions that read a
/// sequence by a name that can be computed.
fn is_dynamic_sequence_function(name: &str) -> bool {
    name.eq_ignore_ascii_case("dynamic-next-value")
        || name.eq_ignore_ascii_case("dynamic-current-value")
}

/// Built-ins whose single operand names a stream.
fn is_stream_operand_function(name: &str) -> bool {
    ["page-number", "line-counter", "page-size", "seek"]
        .iter()
        .any(|f| name.eq_ignore_ascii_case(f))
}

/// The argument of a `CAST`, `TYPE-OF` or `GET-CLASS` call that names a type,
/// with the name as written. The parser models all three as ordinary calls, so
/// the operand arrives as a value expression. `None` for another call, and for
/// an operand that is not a name.
pub fn type_operand<'e>(
    name: &Identifier,
    arguments: ExprList,
    pools: &'e AstPools,
) -> Option<(&'e Expression, String)> {
    let callee = pools.ident(*name);
    let args = pools.exprs(arguments);
    let operand = if callee.eq_ignore_ascii_case("cast") || callee.eq_ignore_ascii_case("type-of") {
        pools.expr(*args.get(1)?)
    } else if callee.eq_ignore_ascii_case("get-class") {
        pools.expr(*args.first()?)
    } else {
        return None;
    };
    let raw = dotted_name(operand, pools)?;
    Some((operand, raw))
}

/// Project one header identifier into a [`SupertypeRef`](crate::SupertypeRef).
///
/// [`IndexName::new`] folds for identity while keeping the source spelling, which
/// is what the index needs to derive a candidate file path on a case-sensitive
/// filesystem. Called once per name in a class header, so the two intern lookups
/// it costs are not on any hot path.
fn supertype_ref(id: &Identifier, pools: &AstPools) -> crate::SupertypeRef {
    crate::SupertypeRef {
        name: crate::IndexName::new(pools.ident(*id)),
        name_span: identifier_span(id),
    }
}

/// Whether a member is reachable in `role`.
///
/// The subclass answer defers to [`MemberDescriptor::inherited_by_subclass`] so
/// the index's own inheritance policy — including its conservative reading of
/// package-private, which it does not model — is stated in exactly one place.
/// The outside answer is spelled out here because it is this pass's policy, not
/// the index's: a class reached through a value or a type name offers only its
/// `PUBLIC` surface.
/// The namespace a member of the kind `kind` resolves in, or `None` for a kind that the index
/// does not report. The index reports methods and properties and the data members; a kind that
/// gained membership later must choose its own namespace rather than defaulting into one.
fn member_namespace(kind: SymbolKind) -> Option<NamespaceId> {
    match kind {
        SymbolKind::Function => Some(NamespaceId::Functions),
        SymbolKind::Property
        | SymbolKind::Variable
        | SymbolKind::Dataset
        | SymbolKind::DataSource => Some(NamespaceId::Values),
        SymbolKind::Buffer | SymbolKind::TempTable => Some(NamespaceId::Buffers),
        SymbolKind::Event => Some(NamespaceId::Events),
        _ => None,
    }
}

/// Record one member a level contributes to the surface of a class, in the entry of `key`.
///
/// The surface is read breadth-first over the whole ancestor chain, so one name arrives more
/// than once for an `OVERRIDE` and for a class that inherits an interface's contract as well as
/// for a genuine overload. A declaration with the parameter list of a nearer one is the same
/// method; ABL requires an `OVERRIDE` to keep the return type, so the nearer one has the right
/// type. A pair that oxabl cannot tell apart keeps both, and opens the set.
fn add_inherited(
    (inherited, levels): (
        &mut FxHashMap<(SymbolId, OxablAtom), InheritedMember>,
        &[SurfaceLevel],
    ),
    key: (SymbolId, OxablAtom),
    (kind, namespace): (SymbolKind, NamespaceId),
    candidate: InheritedCandidate,
    record: Option<MemberRecord>,
) {
    match inherited.entry(key) {
        std::collections::hash_map::Entry::Occupied(mut entry) => {
            let existing = entry.get_mut();
            if existing.kind != SymbolKind::Function || kind != SymbolKind::Function {
                return;
            }
            let mut unclear = false;
            for kept in &existing.candidates {
                match kept.sameness(&candidate, levels) {
                    // The method that a nearer declaration overrides.
                    Sameness::Same => return,
                    Sameness::Unclear => unclear = true,
                    Sameness::Different => {}
                }
            }
            existing.open |= unclear;
            existing.candidates.push(candidate);
        }
        std::collections::hash_map::Entry::Vacant(entry) => {
            entry.insert(InheritedMember {
                kind,
                namespace,
                candidates: smallvec::smallvec![candidate],
                record,
                symbol: None,
                open: false,
                probed: false,
            });
        }
    }
}

fn member_reachable(member: &MemberDescriptor, role: MemberRole) -> bool {
    match role {
        MemberRole::Subclass => member.inherited_by_subclass(),
        MemberRole::Outside => match member.access {
            AccessModifier::Public => true,
            AccessModifier::Protected
            | AccessModifier::Private
            | AccessModifier::PackagePrivate
            | AccessModifier::PackageProtected => false,
        },
    }
}

/// Whether `method` is one of the methods of a class event.
fn is_event_method(method: &str) -> bool {
    ["Publish", "Subscribe", "Unsubscribe"]
        .iter()
        .any(|name| method.eq_ignore_ascii_case(name))
}

/// Whether a lookup in `namespaces` can reach a member row of the built-in catalog: a method,
/// a property, a variable, an enum value or an event. No row is a buffer or a table.
fn is_member_namespace(namespaces: &[NamespaceId]) -> bool {
    namespaces.iter().any(|ns| {
        matches!(
            ns,
            NamespaceId::Functions | NamespaceId::Values | NamespaceId::Events
        )
    })
}

fn access_flag(access: AccessModifier) -> SymbolFlags {
    match access {
        AccessModifier::Public => SymbolFlags::PUBLIC,
        AccessModifier::Private => SymbolFlags::PRIVATE,
        AccessModifier::Protected => SymbolFlags::PROTECTED,
        AccessModifier::PackagePrivate => SymbolFlags::PACKAGE_PRIVATE,
        AccessModifier::PackageProtected => {
            SymbolFlags::PACKAGE_PRIVATE.union(SymbolFlags::PROTECTED)
        }
    }
}

fn flag_if(cond: bool, f: SymbolFlags) -> SymbolFlags {
    if cond { f } else { SymbolFlags::empty() }
}

/// Map the mutually-exclusive `[NEW [GLOBAL]] SHARED` declaration booleans to
/// their `SymbolFlags`. At most one input is ever true (ast-invariants.md §12),
/// so at most one bit is set; all-false yields `SymbolFlags::empty()`.
fn shared_flags(is_shared: bool, is_new_shared: bool, is_new_global_shared: bool) -> SymbolFlags {
    flag_if(is_shared, SymbolFlags::SHARED)
        | flag_if(is_new_shared, SymbolFlags::NEW_SHARED)
        | flag_if(is_new_global_shared, SymbolFlags::NEW_GLOBAL_SHARED)
}

fn wrap_extent(ty: ResolvedType, extent: Option<u32>) -> ResolvedType {
    match extent {
        None => ty,
        Some(n) => ResolvedType::Array {
            element: Box::new(ty),
            // ABL extent `0` is dynamic; represent as `None`.
            extent: if n == 0 { None } else { Some(n) },
        },
    }
}

/// Whether `name`'s first segment is a namespace the AVM ships rather than one a
/// workspace supplies.
///
/// `Progress.*`, `OpenEdge.*`, `System.*`, and `Microsoft.*` resolve to class
/// libraries that come with OpenEdge (the last two through .NET interop), and
/// `Infragistics.*` and `Telerik.*` are the control suites that the .NET GUI most
/// often uses. None of them has source on any search path, so their absence is
/// not a fact about the user's workspace and reporting them would make
/// `undefined-symbol` fire on correct, ordinary code — the fastest way to lose a
/// rule's credibility. A catalog of .NET types extends this list with the
/// namespaces it holds (`ResolveWalker::tried_a_dotnet_namespace`).
///
/// Prefix comparison on the *folded* name, which is what the resolve pass carries
/// and what ABL's case-insensitivity requires. The dot is part of each prefix so a
/// user class named `Systems.Cache` is not swept up by `System`.
fn is_system_namespace(name: &OxablAtom) -> bool {
    const SHIPPED: [&str; 6] = [
        "progress.",
        "openedge.",
        "system.",
        "microsoft.",
        "infragistics.",
        "telerik.",
    ];
    let folded = name.as_str();
    SHIPPED.iter().any(|prefix| folded.starts_with(prefix))
}

/// Whether any spelling the search over `imports` *would have tried* for the type
/// name `raw` lives in a namespace the AVM ships. See
/// [`ResolveWalker::tried_a_shipped_namespace`].
fn names_shipped_class(imports: &ImportContext, raw: &str) -> bool {
    if is_system_namespace(&fold_atom(raw)) {
        return true;
    }
    // An explicit import is the name's meaning; no wildcard is consulted past it.
    let mut explicit = imports.explicit_all(raw).peekable();
    if explicit.peek().is_some() {
        return explicit.any(|qualified| is_system_namespace(&fold_atom(qualified)));
    }
    // A wildcard or the implicit import only presumes the name: an import the
    // index never read may be an explicit one that outranks both.
    if imports.has_unseen_imports() {
        return false;
    }
    (!raw.contains('.')
        && imports
            .prefixes()
            .any(|prefix| is_system_namespace(&fold_atom(prefix))))
        || imports.implicit_lang_class(raw).is_some()
}

/// Whether `folded` starts with one of the lower-cased `[build.external_packages]`
/// prefixes.
fn matches_external_prefix(folded: &str, prefixes: &[String]) -> bool {
    prefixes
        .iter()
        .any(|prefix| folded.starts_with(prefix.as_str()))
}

/// Whether any spelling the search over `imports` would have tried for `raw`
/// lies under a configured `[build.external_packages]` prefix.
fn names_external_package(imports: &ImportContext, prefixes: &[String], raw: &str) -> bool {
    if prefixes.is_empty() {
        return false;
    }
    if matches_external_prefix(fold_atom(raw).as_ref(), prefixes) {
        return true;
    }
    let mut explicit = imports.explicit_all(raw).peekable();
    if explicit.peek().is_some() {
        return explicit
            .any(|qualified| matches_external_prefix(fold_atom(qualified).as_ref(), prefixes));
    }
    if imports.has_unseen_imports() {
        return false;
    }
    !raw.contains('.')
        && imports
            .prefixes()
            .any(|prefix| matches_external_prefix(fold_atom(prefix).as_ref(), prefixes))
}

/// What the supertype name `raw`, written in a file with `imports`, means.
pub(crate) enum SupertypeLookup {
    /// A class or interface the index knows, or could not read.
    Class(IndexName),
    /// A built-in type, and the answer is sure: every earlier candidate was looked up.
    Builtin(BuiltinTypeId),
    /// An import from an assembly, which no workspace file supplies.
    Assembly,
    /// No candidate is a class the index knows.
    Missing {
        /// The name is `Progress.Lang.Object`.
        root_object: bool,
        /// The AVM supplies the class.
        shipped: bool,
    },
}

/// The one reading of a supertype name that the member walks share.
///
/// A candidate the index answers anything but `NotFound` for is the class: the
/// caller then asks what the index says about it.
pub(crate) fn lookup_supertype(
    index: &dyn WorkspaceIndex,
    imports: &ImportContext,
    raw: &str,
) -> SupertypeLookup {
    lookup_supertype_in(&crate::surface::WorkspaceClasses(index), imports, raw)
}

/// [`lookup_supertype`] over any class source.
pub(crate) fn lookup_supertype_in(
    source: &dyn crate::surface::ClassSource,
    imports: &ImportContext,
    raw: &str,
) -> SupertypeLookup {
    lookup_supertype_with(imports, raw, source.searches_paths(), |name| {
        !matches!(source.class(name), IndexAnswer::NotFound)
    })
}

/// The reading of a supertype name that every caller shares, in the compiler order of a type
/// name ([`lookup_candidate`]): a `Progress.*` candidate is the built-in type and the source is
/// not asked, and an `OpenEdge.*` or `Ccs.*` candidate asks the source first. `knows` says
/// whether the source has a class of a name; `searched` says that a miss of the source is a fact
/// (it looked on its paths). The answer is a built-in type only when it is sure: every earlier
/// candidate was looked up. Another answer is the class of the source, or no class.
pub(crate) fn lookup_supertype_with(
    imports: &ImportContext,
    raw: &str,
    searched: bool,
    mut knows: impl FnMut(&IndexName) -> bool,
) -> SupertypeLookup {
    let mut sure = raw.contains('.') || !imports.has_unseen_imports();
    for candidate in imports.candidates(raw) {
        let ImportCandidate::Name(name) = candidate else {
            return SupertypeLookup::Assembly;
        };
        match lookup_candidate(&name, || knows(&name).then_some(())) {
            CandidateAnswer::Builtin(ty) if sure => return SupertypeLookup::Builtin(ty),
            // Not sure: a workspace class that oxabl did not look up may be the one.
            CandidateAnswer::Builtin(_) => {}
            CandidateAnswer::Index(()) => return SupertypeLookup::Class(name),
            CandidateAnswer::Next => sure &= searched,
        }
    }
    SupertypeLookup::Missing {
        root_object: names_root_object(imports, raw),
        shipped: names_shipped_class(imports, raw),
    }
}

/// Whether a statement of `form` names a table with the word `written` at
/// `place`. The reader also takes the words of a form that the parser does not
/// model, and of the text around the tables of one that it does: a widget, a
/// frame, an index or a query there can be named as a table.
fn names_a_table(form: StatementForm, place: Operand, written: &str) -> bool {
    if !matches!(
        form,
        StatementForm::DefineQuery
            | StatementForm::OpenQuery
            | StatementForm::Insert
            | StatementForm::RawTransfer
            | StatementForm::Underline
            | StatementForm::Choose
            | StatementForm::DefineFrame
    ) {
        return false;
    }
    match place {
        Operand::Record | Operand::Source | Operand::Target => true,
        // A bare word here is a field, a variable or an option.
        Operand::Field | Operand::Where | Operand::By => written.contains('.'),
        _ => false,
    }
}

/// Whether the supertype name `raw`, written in a file with `imports`, is
/// `Progress.Lang.Object`.
fn names_root_object(imports: &ImportContext, raw: &str) -> bool {
    const OBJECT: &str = "progress.lang.object";
    match imports.explicit_qualified(raw) {
        Some(qualified) => qualified.eq_ignore_ascii_case(OBJECT),
        None => raw.eq_ignore_ascii_case(OBJECT) || raw.eq_ignore_ascii_case("object"),
    }
}

/// The name a class that did not resolve is reported under, for `raw` written in
/// a file with `imports`. See [`ResolveWalker::class_miss_key`].
fn miss_key(imports: &ImportContext, raw: &str) -> OxablAtom {
    match imports.explicit(raw) {
        Some(qualified) => qualified.as_atom().clone(),
        None => fold_atom(raw),
    }
}

/// Whether `folded`, a bare case-folded type name, is a class in `Progress.Lang`.
///
/// The AVM imports that namespace into every source file, so these names resolve
/// with no `USING`. The list is the documented class set of the namespace; a
/// wildcard cannot be used instead, since it would exempt every unknown bare name.
pub(crate) fn is_implicit_lang_class(folded: &str) -> bool {
    matches!(
        folded,
        "apperror"
            | "class"
            | "enum"
            | "error"
            | "flagsenum"
            | "lockconflict"
            | "messagingerror"
            | "messagingerrorabort"
            | "messagingerrorfatal"
            | "messagingerrorretriable"
            | "object"
            | "oerequestinfo"
            | "oeversioninfo"
            | "parameterlist"
            | "proerror"
            | "soapfaulterror"
            | "stop"
            | "stopafter"
            | "stoperror"
            | "syserror"
            | "userinterrupt"
    )
}

// Retain common folded atoms between roots without entering the shared intern
// table on every reference. A collision replaces one slot; equality uses bytes.
#[derive(Clone)]
struct FoldedAtom {
    bytes: [u8; 64],
    len: usize,
    atom: OxablAtom,
}

/// The longest string `string_cache` stores inside the atom itself.
const MAX_INLINE_ATOM_LEN: usize = 7;

thread_local! {
    static FOLDED: std::cell::RefCell<Vec<Option<FoldedAtom>>> =
        std::cell::RefCell::new(vec![None; 1024]);
}

/// Build the cached bare-field lookup data for one scope that binds buffers.
fn build_scope_bare_fields(
    tree: &ScopeTree,
    symbols: &SymbolTable,
    sid: ScopeId,
) -> ScopeBareFields {
    let mut opaque = false;
    let mut seen: FxHashSet<RecordSource> = FxHashSet::default();
    let mut schema_tables: SmallVec<[TableId; 4]> = SmallVec::new();
    let mut tt_fields: FxHashMap<FoldedNameId, TempFieldEntry> = FxHashMap::default();
    let mut tt_like_schema: SmallVec<[(SymbolId, TableId); 2]> = SmallVec::new();

    let buffers = tree.get(sid).bindings.get(NamespaceId::Buffers);
    for (_name, bsym) in buffers.into_iter().flat_map(BindingMap::iter) {
        let Some(record) = symbols.record_source(bsym) else {
            opaque = true;
            continue;
        };
        if !seen.insert(record) {
            continue;
        }
        match record {
            RecordSource::Schema(tid) => schema_tables.push(tid),
            RecordSource::TempTable(tt) => {
                index_temp_table_fields(tree, symbols, tt, &mut tt_fields, &mut tt_like_schema);
            }
        }
    }

    ScopeBareFields {
        opaque,
        schema_tables,
        tt_fields,
        tt_like_schema,
    }
}

/// Record every field declared by `tt` (and its `LIKE` temp-table chain) into
/// `tt_fields`, and record its terminal `LIKE` schema table if any.
fn index_temp_table_fields(
    tree: &ScopeTree,
    symbols: &SymbolTable,
    tt: SymbolId,
    tt_fields: &mut FxHashMap<FoldedNameId, TempFieldEntry>,
    tt_like_schema: &mut SmallVec<[(SymbolId, TableId); 2]>,
) {
    // Fast path: most temp-tables have no `LIKE` clause, so fields are unique
    // within `tt` and need no shadowing set.
    if symbols.temp_table_like(tt).is_none() {
        if let Some(fields_scope) = symbols.temp_table_fields(tt)
            && let Some(values) = tree.get(fields_scope).bindings.get(NamespaceId::Values)
        {
            for (name, sym) in values.iter() {
                record_tt_field(tt_fields, name, tt, sym);
            }
        }
        return;
    }

    let mut shadowed: FxHashSet<FoldedNameId> = FxHashSet::default();
    let mut curr = tt;
    for depth in 0u8..=9 {
        if let Some(fields_scope) = symbols.temp_table_fields(curr)
            && let Some(values) = tree.get(fields_scope).bindings.get(NamespaceId::Values)
        {
            for (name, sym) in values.iter() {
                if shadowed.insert(name) {
                    record_tt_field(tt_fields, name, tt, sym);
                }
            }
        }
        if depth > 8 {
            break;
        }
        match symbols.temp_table_like(curr) {
            Some(RecordSource::TempTable(like)) => curr = like,
            Some(RecordSource::Schema(tid)) => {
                tt_like_schema.push((tt, tid));
                break;
            }
            None => break,
        }
    }
}

fn record_tt_field(
    tt_fields: &mut FxHashMap<FoldedNameId, TempFieldEntry>,
    name: FoldedNameId,
    tt: SymbolId,
    sym: SymbolId,
) {
    match tt_fields.get_mut(&name) {
        Some(entry) => *entry = TempFieldEntry::Ambiguous,
        None => {
            tt_fields.insert(name, TempFieldEntry::Unique(tt, sym));
        }
    }
}

/// Whether `tt` or any `LIKE` temp-table ancestor declares `name` directly.
fn temp_table_declares_field(
    tree: &ScopeTree,
    symbols: &SymbolTable,
    tt: SymbolId,
    name: FoldedNameId,
) -> bool {
    let mut curr = tt;
    for depth in 0u8..=9 {
        if let Some(fields_scope) = symbols.temp_table_fields(curr)
            && tree
                .get(fields_scope)
                .get_in(NamespaceId::Values, name)
                .is_some()
        {
            return true;
        }
        if depth > 8 {
            return false;
        }
        match symbols.temp_table_like(curr) {
            Some(RecordSource::TempTable(like)) => curr = like,
            Some(RecordSource::Schema(_)) | None => return false,
        }
    }
    false
}

/// Look up bare field `(name, atom)` against a scope's precomputed buffer index.
fn lookup_bare_in_scope(
    entry: &ScopeBareFields,
    (name, atom): (Option<FoldedNameId>, &OxablAtom),
    schema: &oxabl_schema::Schema,
    tree: &ScopeTree,
    symbols: &SymbolTable,
) -> ScopeBareMatch {
    let mut exact_count: u8 = 0;
    let mut exact_hit: Option<(RecordSource, FieldHit)> = None;
    let mut prefix_count: u8 = 0;
    let mut prefix_hit: Option<(RecordSource, FieldHit)> = None;
    let mut prefix_ambiguous = false;

    if let Some(name) = name
        && let Some(tt_hit) = entry.tt_fields.get(&name)
    {
        match *tt_hit {
            TempFieldEntry::Unique(tt, sym) => {
                exact_count = 1;
                exact_hit = Some((RecordSource::TempTable(tt), FieldHit::Declared(sym)));
            }
            TempFieldEntry::Ambiguous => {
                exact_count = 2;
            }
        }
    }

    if exact_count < 2 {
        for &(tt, tid) in &entry.tt_like_schema {
            if let Some(field) = schema.get_by_id(tid).and_then(|t| t.get_field(atom))
                && !name.is_some_and(|n| temp_table_declares_field(tree, symbols, tt, n))
            {
                exact_count = exact_count.saturating_add(1);
                if exact_count == 1 {
                    exact_hit = Some((
                        RecordSource::TempTable(tt),
                        FieldHit::Schema(tid, ResolvedType::from_schema_field(field)),
                    ));
                } else {
                    break;
                }
            }
        }
    }

    for &tid in &entry.schema_tables {
        let Some(table) = schema.get_by_id(tid) else {
            continue;
        };
        match table.resolve_field(atom) {
            FieldResolution::Unique(field) => {
                let hit = FieldHit::Schema(tid, ResolvedType::from_schema_field(field));
                if field.name == *atom {
                    exact_count = exact_count.saturating_add(1);
                    if exact_count == 1 {
                        exact_hit = Some((RecordSource::Schema(tid), hit));
                    } else {
                        break;
                    }
                } else if exact_count == 0 {
                    prefix_count = prefix_count.saturating_add(1);
                    if prefix_count == 1 {
                        prefix_hit = Some((RecordSource::Schema(tid), hit));
                    }
                }
            }
            FieldResolution::Ambiguous => prefix_ambiguous = true,
            FieldResolution::NotFound => {}
        }
    }

    if exact_count == 1
        && let Some((record, hit)) = exact_hit
    {
        ScopeBareMatch::Unique(record, hit)
    } else if exact_count >= 2 {
        ScopeBareMatch::Ambiguous
    } else if prefix_count == 1
        && !prefix_ambiguous
        && let Some((record, hit)) = prefix_hit
    {
        ScopeBareMatch::Unique(record, hit)
    } else if prefix_count >= 2 || prefix_ambiguous {
        ScopeBareMatch::Ambiguous
    } else {
        ScopeBareMatch::None
    }
}

/// Intern a string that is already ASCII-lowercased (from [`FoldedNames::text`]),
/// avoiding the stack copy, lowercasing loop, and UTF-8 check of [`fold_atom`].
#[inline]
fn atom_from_folded(folded: &str) -> OxablAtom {
    debug_assert!(
        !folded.bytes().any(|b| b.is_ascii_uppercase()),
        "atom_from_folded expects ASCII-lowercased text: {folded:?}"
    );
    if folded.len() <= MAX_INLINE_ATOM_LEN {
        return OxablAtom::from(folded);
    }
    atom_from_folded_cached(folded)
}

#[inline(never)]
fn atom_from_folded_cached(folded: &str) -> OxablAtom {
    let bytes = folded.as_bytes();
    const INLINE: usize = 64;
    if bytes.len() <= INLINE {
        use std::hash::{Hash, Hasher};
        let mut hash = rustc_hash::FxHasher::default();
        folded.hash(&mut hash);
        let slot = usize::try_from(hash.finish() & 1023).unwrap_or(0);
        FOLDED.with(|cache| {
            let mut cache = cache.borrow_mut();
            if let Some(entry) = &cache[slot]
                && entry.bytes[..entry.len] == *bytes
            {
                return entry.atom.clone();
            }
            let atom = OxablAtom::from(folded);
            let mut buf = [0u8; INLINE];
            buf[..bytes.len()].copy_from_slice(bytes);
            cache[slot] = Some(FoldedAtom {
                bytes: buf,
                len: bytes.len(),
                atom: atom.clone(),
            });
            atom
        })
    } else {
        OxablAtom::from(folded)
    }
}

/// Case-fold and intern an identifier. Shared with [`crate::index`], whose
/// keys must fold identically to the symbol table's names.
#[inline]
pub(crate) fn fold_atom(s: &str) -> OxablAtom {
    let bytes = s.as_bytes();
    // Names this short pack inline into the atom, which beats the cache.
    if bytes.len() <= MAX_INLINE_ATOM_LEN {
        let mut buf = [0u8; MAX_INLINE_ATOM_LEN];
        for (i, &b) in bytes.iter().enumerate() {
            buf[i] = b.to_ascii_lowercase();
        }
        // ASCII lowercasing keeps valid UTF-8 valid, so the check never fails.
        return match std::str::from_utf8(&buf[..bytes.len()]) {
            Ok(folded) => OxablAtom::from(folded),
            Err(_) => OxablAtom::from(s.to_ascii_lowercase()),
        };
    }
    fold_atom_cached(s)
}

#[inline(never)]
fn fold_atom_cached(s: &str) -> OxablAtom {
    let bytes = s.as_bytes();
    const INLINE: usize = 64;
    if bytes.len() <= INLINE {
        let mut buf = [0u8; INLINE];
        for (i, &b) in bytes.iter().enumerate() {
            buf[i] = b.to_ascii_lowercase();
        }
        // ASCII lowercasing keeps valid UTF-8 valid, so the check never fails.
        let Ok(folded) = std::str::from_utf8(&buf[..bytes.len()]) else {
            return OxablAtom::from(s.to_ascii_lowercase());
        };
        use std::hash::{Hash, Hasher};
        let mut hash = rustc_hash::FxHasher::default();
        folded.hash(&mut hash);
        let slot = usize::try_from(hash.finish() & 1023).unwrap_or(0);
        FOLDED.with(|cache| {
            let mut cache = cache.borrow_mut();
            if let Some(entry) = &cache[slot]
                && entry.bytes[..entry.len] == *folded.as_bytes()
            {
                return entry.atom.clone();
            }
            let atom = OxablAtom::from(folded);
            cache[slot] = Some(FoldedAtom {
                bytes: buf,
                len: bytes.len(),
                atom: atom.clone(),
            });
            atom
        })
    } else {
        OxablAtom::from(s.to_ascii_lowercase())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{ClassDescriptor, IndexRevision, NamespaceId, SymbolKind, WorkspaceIndex};
    use oxabl_ast::{
        AccessModifier, BooleanLiteral, BufferTarget, DataType, DatasetDef, Expression,
        ExpressionKind, Identifier, IntegerLiteral, Literal, LockType, ParameterDirection,
        ParameterType, PropertyDef, Span, Statement, StatementKind, TempTableDef, TempTableField,
        TriggerProcedureDef, TypeSource,
    };
    use oxabl_common::FileId;
    use oxabl_schema::Schema;

    // ---- Helpers ---------------------------------------------------------

    thread_local! {
        static TEST_POOLS: std::cell::RefCell<AstPools> = const {
            std::cell::RefCell::new(AstPools::new())
        };
    }

    fn push_name(s: &str) -> oxabl_ast::NameId {
        TEST_POOLS.with(|p| p.borrow_mut().names.push(s))
    }

    fn push_expr(e: Expression) -> ExprId {
        TEST_POOLS.with(|p| p.borrow_mut().exprs.push(e))
    }

    fn push_list(items: &[ExprId]) -> ExprList {
        TEST_POOLS.with(|p| p.borrow_mut().exprs.push_list(items))
    }

    fn push_assigns(pairs: &[AssignPair]) -> oxabl_ast::AssignList {
        TEST_POOLS.with(|p| p.borrow_mut().stmts.push_assigns(pairs))
    }

    fn push_run_args(args: &[RunArgument]) -> oxabl_ast::RunArgList {
        TEST_POOLS.with(|p| p.borrow_mut().stmts.push_run_args(args))
    }

    /// Store a hand-built statement list in the thread's pools.
    fn list(stmts: Vec<Statement>) -> StmtList {
        TEST_POOLS.with(|p| {
            let mut pools = p.borrow_mut();
            let ids: Vec<_> = stmts.into_iter().map(|s| pools.stmts.push(s)).collect();
            pools.stmts.push_list(&ids)
        })
    }

    /// Store one hand-built statement in the thread's pools.
    fn sid(stmt: Statement) -> StmtId {
        TEST_POOLS.with(|p| p.borrow_mut().stmts.push(stmt))
    }

    /// The program that `stmts` makes. Call it before `with_ctx`, which holds
    /// the pools.
    fn prog(stmts: &[Statement]) -> StmtList {
        list(stmts.to_vec())
    }

    fn expr_nid(id: ExprId) -> NodeId {
        TEST_POOLS.with(|p| p.borrow().expr(id).id)
    }

    fn with_ctx<R>(src: &str, schema: &Schema, f: impl FnOnce(&AnalysisContext<'_>) -> R) -> R {
        TEST_POOLS.with(|p| {
            let pools = p.borrow();
            let ctx = AnalysisContext::new(FileId::UNKNOWN, src, schema, &pools);
            f(&ctx)
        })
    }

    fn id(name: &str) -> Identifier {
        Identifier {
            span: Span {
                start: 0,
                end: name.len() as u32,
            },
            name: push_name(name),
        }
    }

    fn stmt(kind: StatementKind) -> Statement {
        Statement::new(kind)
    }

    fn run(stmts: Vec<Statement>) -> (ScopeTree, SymbolTable, Vec<Diagnostic>) {
        let schema = Schema::empty();
        let program = prog(&stmts);
        with_ctx("", &schema, |ctx| {
            let (tree, symbols, diags, _rev) = declare_pass(program, ctx);
            (tree, symbols, diags)
        })
    }

    fn find_symbol<'t>(
        tree: &'t ScopeTree,
        symbols: &'t SymbolTable,
        ns: NamespaceId,
        name: &str,
    ) -> Option<&'t Symbol> {
        let sym = tree.resolve_name(ScopeId::ROOT, ns, name)?;
        Some(symbols.get(sym))
    }

    fn var_stmt(name: &str, ty: DataType) -> Statement {
        stmt(StatementKind::VariableDeclaration {
            access: None,
            is_static: false,
            name: id(name),
            type_source: TypeSource::Explicit(ty),
            initial_value: None,
            no_undo: false,
            extent: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })
    }

    fn var_stmt_extent(name: &str, ty: DataType, extent: u32) -> Statement {
        stmt(StatementKind::VariableDeclaration {
            access: None,
            is_static: false,
            name: id(name),
            type_source: TypeSource::Explicit(ty),
            initial_value: None,
            no_undo: false,
            extent: Some(extent),
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })
    }

    fn param_stmt(name: &str, dir: ParameterDirection, ty: DataType) -> Statement {
        stmt(StatementKind::DefineParameter {
            direction: dir,
            param_type: ParameterType::Variable {
                name: id(name),
                type_source: TypeSource::Explicit(ty),
                no_undo: false,
                extent: None,
            },
        })
    }

    // ---- Tests -----------------------------------------------------------

    #[test]
    fn declares_simple_variable() {
        let (tree, symbols, diags) = run(vec![var_stmt("x", DataType::Integer)]);
        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "x").unwrap();
        assert_eq!(s.kind, SymbolKind::Variable);
        assert_eq!(
            s.data_type,
            Some(ResolvedType::Primitive(crate::PrimitiveTy::Integer))
        );
    }

    #[test]
    fn variable_decl_is_case_insensitive() {
        let (tree, symbols, _) = run(vec![var_stmt("MyVar", DataType::Character)]);
        assert!(find_symbol(&tree, &symbols, NamespaceId::Values, "myvar").is_some());
        assert!(find_symbol(&tree, &symbols, NamespaceId::Values, "MYVAR").is_some());
    }

    #[test]
    fn variable_with_extent_wraps_in_array_type() {
        let (tree, symbols, _) = run(vec![var_stmt_extent("arr", DataType::Integer, 5)]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "arr").unwrap();
        match s.data_type.as_ref().unwrap() {
            ResolvedType::Array { extent, .. } => assert_eq!(*extent, Some(5)),
            other => panic!("expected Array type, got {other:?}"),
        }
    }

    #[test]
    fn variable_with_dynamic_extent_carries_none() {
        let (tree, symbols, _) = run(vec![var_stmt_extent("arr", DataType::Integer, 0)]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "arr").unwrap();
        match s.data_type.as_ref().unwrap() {
            ResolvedType::Array { extent, .. } => assert_eq!(*extent, None),
            other => panic!("expected Array type, got {other:?}"),
        }
    }

    #[test]
    fn variable_like_leaves_type_none() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::VariableDeclaration {
            access: None,
            is_static: false,
            name: id("x"),
            type_source: TypeSource::Like {
                source: id("Customer.CustNum"),
            },
            initial_value: None,
            no_undo: false,
            extent: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "x").unwrap();
        assert!(s.data_type.is_none());
    }

    #[test]
    fn duplicate_variable_in_same_scope_emits_sem0001() {
        let (_tree, _symbols, diags) = run(vec![
            var_stmt("x", DataType::Integer),
            var_stmt("x", DataType::Character),
        ]);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, diagnostics::SEM0001);
    }

    #[test]
    fn blob_as_local_emits_sem0003() {
        let (_t, _s, diags) = run(vec![var_stmt("b", DataType::Blob)]);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, diagnostics::SEM0003);
    }

    #[test]
    fn clob_as_local_emits_sem0003() {
        let (_t, _s, diags) = run(vec![var_stmt("c", DataType::Clob)]);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, diagnostics::SEM0003);
    }

    #[test]
    fn input_parameter_declared_in_values() {
        let (tree, symbols, _) = run(vec![param_stmt(
            "p",
            ParameterDirection::Input,
            DataType::Integer,
        )]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "p").unwrap();
        assert_eq!(s.kind, SymbolKind::Parameter);
        assert!(s.flags.contains(SymbolFlags::PARAM_INPUT));
    }

    #[test]
    fn output_parameter_carries_output_flag() {
        let (tree, symbols, _) = run(vec![param_stmt(
            "o",
            ParameterDirection::Output,
            DataType::Integer,
        )]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "o").unwrap();
        assert!(s.flags.contains(SymbolFlags::PARAM_OUTPUT));
    }

    #[test]
    fn input_output_parameter_carries_inout_flag() {
        let (tree, symbols, _) = run(vec![param_stmt(
            "io",
            ParameterDirection::InputOutput,
            DataType::Integer,
        )]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "io").unwrap();
        assert!(s.flags.contains(SymbolFlags::PARAM_INPUT_OUT));
    }

    #[test]
    fn buffer_parameter_lives_in_buffers_namespace() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineParameter {
            direction: ParameterDirection::Input,
            param_type: ParameterType::Buffer {
                name: id("buf"),
                target: id("Customer"),
            },
        })]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Buffers, "buf").unwrap();
        assert_eq!(s.kind, SymbolKind::Buffer);
    }

    #[test]
    fn define_buffer_lives_in_buffers() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineBuffer {
            access: None,
            is_static: false,
            name: id("bCust"),
            target: BufferTarget::Table(id("Customer")),
            preselect: false,
            label: None,
            xml_options: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Buffers, "bCust").unwrap();
        assert_eq!(s.kind, SymbolKind::Buffer);
    }

    #[test]
    fn define_temp_table_declares_table_and_fields() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineTempTable(Box::new(
            TempTableDef {
                access: None,
                is_static: false,
                name: id("ttCust"),
                no_undo: false,
                like_table: None,
                validate: false,
                use_indexes: vec![],
                fields: vec![
                    TempTableField {
                        name: id("CustNum"),
                        type_source: TypeSource::Explicit(DataType::Integer),
                        validate: false,
                        initial_value: None,
                        extent: None,
                        span: Span::DUMMY,
                    },
                    TempTableField {
                        name: id("Name"),
                        type_source: TypeSource::Explicit(DataType::Character),
                        validate: false,
                        initial_value: None,
                        extent: None,
                        span: Span::DUMMY,
                    },
                ],
                indexes: vec![],
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            },
        )))]);
        assert!(find_symbol(&tree, &symbols, NamespaceId::Buffers, "ttCust").is_some());
        // Fields live in the temp-table's own child scope, not program scope.
        let (_, cust_num) = symbols
            .iter()
            .find(|(_, s)| s.kind == SymbolKind::Field && s.name == fold_atom("custnum"))
            .expect("field CustNum should be declared");
        assert_eq!(cust_num.kind, SymbolKind::Field);
        assert_eq!(
            tree.get(cust_num.declared_in).kind(),
            ScopeKind::TempTable,
            "temp-table fields must bind in a TempTable scope, not program scope"
        );
        assert_ne!(
            cust_num.declared_in,
            ScopeId::ROOT,
            "temp-table fields must not bind in the file/program scope"
        );
    }

    #[test]
    fn same_field_name_in_two_temp_tables_no_sem0001() {
        // Two temp-tables each with a `line-code` field: identical field
        // names across different temp-tables must not collide (#106).
        let field = |n: &str| TempTableField {
            name: id(n),
            type_source: TypeSource::Explicit(DataType::Character),
            validate: false,
            initial_value: None,
            extent: None,
            span: Span::DUMMY,
        };
        let tt = |name: &str, fname: &str| {
            stmt(StatementKind::DefineTempTable(Box::new(TempTableDef {
                access: None,
                is_static: false,
                name: id(name),
                no_undo: true,
                like_table: None,
                validate: false,
                use_indexes: vec![],
                fields: vec![field(fname)],
                indexes: vec![],
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            })))
        };
        let (tree, symbols, diags) = run(vec![
            tt("tt-order", "line-code"),
            tt("tt-line", "line-code"),
        ]);
        assert!(
            diags.iter().all(|d| d.code.0 != diagnostics::SEM0001),
            "same field name in different temp-tables must not SEM0001: {diags:?}"
        );
        // Both fields exist, each in its own distinct TempTable scope.
        let field_scopes: Vec<_> = symbols
            .iter()
            .filter(|(_, s)| s.kind == SymbolKind::Field && s.name == fold_atom("line-code"))
            .map(|(_, s)| {
                assert_eq!(tree.get(s.declared_in).kind(), ScopeKind::TempTable);
                s.declared_in
            })
            .collect();
        assert_eq!(field_scopes.len(), 2, "both fields should be declared");
        assert_ne!(
            field_scopes[0], field_scopes[1],
            "each temp-table gets its own field scope"
        );
    }

    #[test]
    fn duplicate_field_in_same_temp_table_still_sem0001() {
        // A field declared twice in the SAME temp-table is a genuine
        // duplicate and must still raise SEM0001.
        let field = |n: &str| TempTableField {
            name: id(n),
            type_source: TypeSource::Explicit(DataType::Character),
            validate: false,
            initial_value: None,
            extent: None,
            span: Span::DUMMY,
        };
        let (_, _, diags) = run(vec![stmt(StatementKind::DefineTempTable(Box::new(
            TempTableDef {
                access: None,
                is_static: false,
                name: id("tt-order"),
                no_undo: true,
                like_table: None,
                validate: false,
                use_indexes: vec![],
                fields: vec![field("line-code"), field("line-code")],
                indexes: vec![],
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            },
        )))]);
        assert!(
            diags.iter().any(|d| d.code.0 == diagnostics::SEM0001),
            "duplicate field in one temp-table must SEM0001: {diags:?}"
        );
    }

    #[test]
    fn define_stream_lives_in_streams() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineStream { name: id("s1") })]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Streams, "s1").unwrap();
        assert_eq!(s.kind, SymbolKind::Stream);
    }

    #[test]
    fn define_frame_lives_in_frames() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineFrame {
            name: id("f1"),
            raw_span: Span { start: 0, end: 0 },
            fields: Vec::new(),
        })]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Frames, "f1").unwrap();
        assert_eq!(s.kind, SymbolKind::Frame);
    }

    #[test]
    fn define_event_lives_in_events() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineEvent {
            access: AccessModifier::Public,
            is_static: false,
            is_abstract: false,
            is_override: false,
            name: id("myEvent"),
            delegate: None,
            parameters: list(vec![]),
        })]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Events, "myEvent").unwrap();
        assert_eq!(s.kind, SymbolKind::Event);
    }

    #[test]
    fn procedure_declares_name_and_opens_scope() {
        let (tree, symbols, diags) = run(vec![stmt(StatementKind::Procedure {
            name: id("doThing"),
            body: list(vec![var_stmt("local", DataType::Integer)]),
            is_prototype: false,
            is_external: false,
        })]);
        assert!(diags.is_empty());
        let proc = find_symbol(&tree, &symbols, NamespaceId::Procedures, "doThing").unwrap();
        assert_eq!(proc.kind, SymbolKind::Procedure);
        // `local` must live inside the procedure scope, not the file scope.
        assert!(find_symbol(&tree, &symbols, NamespaceId::Values, "local").is_none());
        // Procedure scope exists.
        let proc_scope = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Procedure)
            .expect("procedure scope");
        assert_eq!(proc_scope.1.owner_node(), stmt(StatementKind::Empty).id);
    }

    #[test]
    fn function_declares_return_type() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("sum"),
            return_type: DataType::Integer,
            body: list(vec![]),
        })]);
        let f = find_symbol(&tree, &symbols, NamespaceId::Functions, "sum").unwrap();
        assert_eq!(
            f.data_type,
            Some(ResolvedType::Primitive(crate::PrimitiveTy::Integer))
        );
    }

    #[test]
    fn class_declares_type_and_opens_scope() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("Foo"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![]),
        })]);
        let c = find_symbol(&tree, &symbols, NamespaceId::Types, "Foo").unwrap();
        assert_eq!(c.kind, SymbolKind::Class);
        assert!(tree.iter().any(|(_, s)| s.kind() == ScopeKind::Class));
    }

    #[test]
    fn abstract_final_class_flags_set() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("Base"),
            inherits: None,
            implements: vec![],
            is_abstract: true,
            is_final: true,
            use_widget_pool: false,
            body: list(vec![]),
        })]);
        let c = find_symbol(&tree, &symbols, NamespaceId::Types, "Base").unwrap();
        assert!(c.flags.contains(SymbolFlags::ABSTRACT));
        assert!(c.flags.contains(SymbolFlags::FINAL));
    }

    #[test]
    fn interface_declares_type() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Interface {
            type_parameters: None,
            supertype_arguments: None,
            name: id("IFoo"),
            inherits: vec![],
            body: list(vec![]),
        })]);
        let i = find_symbol(&tree, &symbols, NamespaceId::Types, "IFoo").unwrap();
        assert_eq!(i.kind, SymbolKind::Interface);
    }

    #[test]
    fn method_in_class_opens_method_scope() {
        let (tree, _symbols, _) = run(vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("C"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![stmt(StatementKind::Method {
                extent: None,
                access: AccessModifier::Public,
                is_static: false,
                is_abstract: false,
                is_override: false,
                is_final: false,
                return_type: None,
                name: id("doIt"),
                parameters: StmtList::EMPTY,
                body: StmtList::EMPTY,
            })]),
        })]);
        assert!(tree.iter().any(|(_, s)| s.kind() == ScopeKind::Method));
    }

    #[test]
    fn constructor_opens_constructor_scope() {
        let (tree, _symbols, _) = run(vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("C"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![stmt(StatementKind::Constructor {
                access: AccessModifier::Public,
                is_static: false,
                parameters: StmtList::EMPTY,
                body: StmtList::EMPTY,
            })]),
        })]);
        assert!(tree.iter().any(|(_, s)| s.kind() == ScopeKind::Constructor));
    }

    #[test]
    fn destructor_opens_destructor_scope() {
        let (tree, _symbols, _) = run(vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("C"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![stmt(StatementKind::Destructor {
                body: StmtList::EMPTY,
            })]),
        })]);
        assert!(tree.iter().any(|(_, s)| s.kind() == ScopeKind::Destructor));
    }

    #[test]
    fn property_declares_symbol_and_accessor_scopes() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Property(Box::new(PropertyDef {
            extent: None,
            access: AccessModifier::Public,
            is_static: false,
            is_abstract: false,
            name: id("Name"),
            data_type: DataType::Character,
            no_undo: false,
            get_body: Some(StmtList::EMPTY),
            set_body: Some(StmtList::EMPTY),
            get_parameters: list(vec![]),
            set_parameters: list(vec![]),
            get_span: None,
            set_span: None,
        })))]);
        let p = find_symbol(&tree, &symbols, NamespaceId::Values, "Name").unwrap();
        assert_eq!(p.kind, SymbolKind::Property);
        assert!(tree.iter().any(|(_, s)| s.kind() == ScopeKind::PropertyGet));
        assert!(tree.iter().any(|(_, s)| s.kind() == ScopeKind::PropertySet));
    }

    #[test]
    fn property_auto_getter_only_still_opens_get_scope() {
        let (tree, _symbols, _) = run(vec![stmt(StatementKind::Property(Box::new(PropertyDef {
            extent: None,
            access: AccessModifier::Public,
            is_static: false,
            is_abstract: false,
            name: id("X"),
            data_type: DataType::Integer,
            no_undo: false,
            get_body: Some(StmtList::EMPTY),
            set_body: None,
            get_parameters: list(vec![]),
            set_parameters: list(vec![]),
            get_span: None,
            set_span: None,
        })))]);
        assert!(tree.iter().any(|(_, s)| s.kind() == ScopeKind::PropertyGet));
        assert!(!tree.iter().any(|(_, s)| s.kind() == ScopeKind::PropertySet));
    }

    #[test]
    fn catch_opens_scope_and_declares_error_var() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Catch {
            error_var: id("e"),
            error_type: "Progress.Lang.Error".into(),
            body: list(vec![]),
        })]);
        let catch_scope = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Catch)
            .expect("catch scope");
        let e = catch_scope.1.get_in(
            NamespaceId::Values,
            tree.names().lookup("e").expect("a declared name"),
        );
        assert!(e.is_some());
        assert_eq!(symbols.get(e.unwrap()).kind, SymbolKind::Variable);
    }

    #[test]
    fn do_loop_counter_lives_in_block_scope() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Do {
            loop_var: Some(id("i")),
            from: Some(push_expr(Expression::new(ExpressionKind::Literal(
                Literal::Integer(IntegerLiteral {
                    span: Span { start: 0, end: 1 },
                    value: 1,
                }),
            )))),
            to: Some(push_expr(Expression::new(ExpressionKind::Literal(
                Literal::Integer(IntegerLiteral {
                    span: Span { start: 0, end: 2 },
                    value: 10,
                }),
            )))),
            by: None,
            while_condition: None,
            transaction: false,
            on_actions: ExprList::EMPTY,
            records: Default::default(),
            body: list(vec![]),
        })]);
        // Counter must not leak into file scope.
        assert!(find_symbol(&tree, &symbols, NamespaceId::Values, "i").is_none());
        let block = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Block)
            .unwrap()
            .1;
        let counter = block
            .get_in(
                NamespaceId::Values,
                tree.names().lookup("i").expect("a declared name"),
            )
            .unwrap();
        assert_eq!(symbols.get(counter).kind, SymbolKind::Variable);
    }

    #[test]
    fn do_loop_counter_binds_existing_variable_and_counts_as_use() {
        // `DEF VAR i` then `DO i = 1 TO 10:` — ABL reuses the already-defined
        // variable as the counter. The loop must count as a use (no LINT0002)
        // and must NOT mint a shadow counter in the block scope, which would
        // otherwise leave the real `i` looking unused.
        let stmts = vec![
            var_stmt_n("i", DataType::Integer),
            stmt_n(StatementKind::Do {
                loop_var: Some(id("i")),
                from: Some(push_expr(Expression::new(ExpressionKind::Literal(
                    Literal::Integer(IntegerLiteral {
                        span: Span { start: 0, end: 1 },
                        value: 1,
                    }),
                )))),
                to: Some(push_expr(Expression::new(ExpressionKind::Literal(
                    Literal::Integer(IntegerLiteral {
                        span: Span { start: 0, end: 2 },
                        value: 10,
                    }),
                )))),
                by: None,
                while_condition: None,
                transaction: false,
                on_actions: ExprList::EMPTY,
                records: Default::default(),
                body: list(vec![]),
            }),
        ];
        let (tree, symbols, _refs, _types) = run_full(&stmts);

        // Exactly one `i` Variable symbol (the outer def) — no block shadow.
        let i_syms: Vec<_> = symbols
            .iter()
            .filter(|(_, s)| s.name == fold_atom("i") && s.kind == SymbolKind::Variable)
            .collect();
        assert_eq!(i_syms.len(), 1, "expected no shadow counter: {i_syms:?}");
        // The loop counts as a use of the counter.
        assert!(
            symbols.get(i_syms[0].0).read_count > 0,
            "DO counter should read the loop variable"
        );

        // The block scope holds no `i` binding of its own.
        let block = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Block)
            .unwrap()
            .1;
        assert!(
            block
                .get_in(
                    NamespaceId::Values,
                    tree.names().lookup("i").expect("a declared name")
                )
                .is_none()
        );
    }

    #[test]
    fn for_each_introduces_implicit_buffer_in_block_scope() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::ForEach {
            buffer: id("Customer"),
            of_relation: None,
            where_clause: None,
            lock_type: LockType::NoLock,
            on_actions: ExprList::EMPTY,
            joins: Default::default(),
            body: list(vec![]),
        })]);
        assert!(find_symbol(&tree, &symbols, NamespaceId::Buffers, "Customer").is_none());
        let block = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Block)
            .unwrap()
            .1;
        assert!(
            block
                .get_in(
                    NamespaceId::Buffers,
                    tree.names().lookup("customer").expect("a declared name")
                )
                .is_some()
        );
    }

    #[test]
    fn block_variable_is_routine_scoped_not_block_local() {
        let (tree, _symbols, diags) = run(vec![
            var_stmt("x", DataType::Integer),
            stmt(StatementKind::Do {
                loop_var: None,
                from: None,
                to: None,
                by: None,
                while_condition: None,
                transaction: false,
                on_actions: ExprList::EMPTY,
                records: Default::default(),
                body: list(vec![var_stmt("x", DataType::Character)]),
            }),
        ]);
        // ABL scopes `DEFINE VARIABLE` to the routine, not the block. The
        // block-nested `x` therefore hoists to the file scope and collides
        // with the file-level `x` — a genuine duplicate, matching ABL's
        // "x already defined" compile error.
        assert!(
            diags.iter().any(|d| d.code.0 == diagnostics::SEM0001),
            "block-nested DEFINE VARIABLE must duplicate the routine-scope name: {diags:?}"
        );
        // The name binds at the routine (file) scope...
        assert!(
            tree.get(ScopeId::ROOT)
                .get_in(
                    NamespaceId::Values,
                    tree.names().lookup("x").expect("a declared name")
                )
                .is_some()
        );
        // ...and NOT in the block scope itself (it was hoisted out).
        let block = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Block)
            .unwrap()
            .1;
        assert!(
            block
                .get_in(
                    NamespaceId::Values,
                    tree.names().lookup("x").expect("a declared name")
                )
                .is_none(),
            "hoisted variable must not bind in the block scope"
        );
    }

    #[test]
    fn same_name_in_separate_routines_is_not_duplicate() {
        // A genuine routine boundary (an internal procedure) is a real scope:
        // the same block-nested name in two different procedures must not
        // collide.
        let a_block = stmt(StatementKind::Do {
            loop_var: None,
            from: None,
            to: None,
            by: None,
            while_condition: None,
            transaction: false,
            on_actions: ExprList::EMPTY,
            records: Default::default(),
            body: list(vec![var_stmt("x", DataType::Integer)]),
        });
        let b_block = stmt(StatementKind::Do {
            loop_var: None,
            from: None,
            to: None,
            by: None,
            while_condition: None,
            transaction: false,
            on_actions: ExprList::EMPTY,
            records: Default::default(),
            body: list(vec![var_stmt("x", DataType::Integer)]),
        });
        let (_tree, _symbols, diags) = run(vec![
            stmt(StatementKind::Procedure {
                name: id("a"),
                body: list(vec![a_block]),
                is_prototype: false,
                is_external: false,
            }),
            stmt(StatementKind::Procedure {
                name: id("b"),
                body: list(vec![b_block]),
                is_prototype: false,
                is_external: false,
            }),
        ]);
        assert!(
            !diags.iter().any(|d| d.code.0 == diagnostics::SEM0001),
            "same name in separate routines must not collide: {diags:?}"
        );
    }

    #[test]
    fn multiple_params_ordered_in_scope() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("calc"),
            return_type: DataType::Integer,
            body: list(vec![
                param_stmt("a", ParameterDirection::Input, DataType::Integer),
                param_stmt("b", ParameterDirection::Input, DataType::Integer),
            ]),
        })]);
        let fn_scope = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Function)
            .unwrap()
            .1;
        assert!(
            fn_scope
                .get_in(
                    NamespaceId::Values,
                    tree.names().lookup("a").expect("a declared name")
                )
                .is_some()
        );
        assert!(
            fn_scope
                .get_in(
                    NamespaceId::Values,
                    tree.names().lookup("b").expect("a declared name")
                )
                .is_some()
        );
        // Function symbol in procedures namespace.
        assert!(find_symbol(&tree, &symbols, NamespaceId::Functions, "calc").is_some());
    }

    #[test]
    fn duplicate_procedure_emits_sem0001() {
        let (_t, _s, diags) = run(vec![
            stmt(StatementKind::Procedure {
                name: id("p"),
                body: list(vec![]),
                is_prototype: false,
                is_external: false,
            }),
            stmt(StatementKind::Procedure {
                name: id("p"),
                body: list(vec![]),
                is_prototype: false,
                is_external: false,
            }),
        ]);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, diagnostics::SEM0001);
    }

    // ---- #69 FUNCTION prototype + definition reconciliation --------------

    #[test]
    fn function_forward_then_definition_no_sem0001() {
        let def = stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("getVal"),
            return_type: DataType::Character,
            body: list(vec![param_stmt(
                "sValue",
                ParameterDirection::Input,
                DataType::Character,
            )]),
        });
        let def_id = def.id;
        let (tree, symbols, diags) = run(vec![
            stmt(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("getVal"),
                return_type: DataType::Character,
                body: list(vec![]), // FORWARD prototype
            }),
            def,
        ]);
        assert!(
            diags.iter().all(|d| d.code.0 != diagnostics::SEM0001),
            "FORWARD + definition must not SEM0001: {diags:?}"
        );
        let s = find_symbol(&tree, &symbols, NamespaceId::Functions, "getval").unwrap();
        assert_eq!(s.declaration, def_id, "symbol should point at definition");
        assert!(
            !s.flags.contains(SymbolFlags::PROTOTYPE),
            "PROTOTYPE flag cleared after merge"
        );
    }

    #[test]
    fn function_in_super_then_definition_no_sem0001() {
        let (_t, _s, diags) = run(vec![
            stmt(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("getVal"),
                return_type: DataType::Character,
                body: list(vec![]), // IN SUPER prototype
            }),
            stmt(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("getVal"),
                return_type: DataType::Character,
                body: list(vec![param_stmt(
                    "s",
                    ParameterDirection::Input,
                    DataType::Character,
                )]),
            }),
        ]);
        assert!(
            diags.iter().all(|d| d.code.0 != diagnostics::SEM0001),
            "IN SUPER + definition must not SEM0001: {diags:?}"
        );
    }

    #[test]
    fn function_prototype_only_no_sem0001() {
        let (tree, symbols, diags) = run(vec![stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("get-value"),
            return_type: DataType::Character,
            body: list(vec![]), // IN hMisc — external only
        })]);
        assert!(diags.is_empty(), "{diags:?}");
        let s = find_symbol(&tree, &symbols, NamespaceId::Functions, "get-value").unwrap();
        assert!(s.flags.contains(SymbolFlags::PROTOTYPE));
    }

    #[test]
    fn function_map_to_prototype_only_no_sem0001() {
        let (tree, symbols, diags) = run(vec![stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("mappedFn"),
            return_type: DataType::Integer,
            body: list(vec![]), // MAP TO … IN handle
        })]);
        assert!(diags.is_empty(), "{diags:?}");
        let s = find_symbol(&tree, &symbols, NamespaceId::Functions, "mappedfn").unwrap();
        assert!(s.flags.contains(SymbolFlags::PROTOTYPE));
    }

    #[test]
    fn function_two_full_definitions_still_sem0001() {
        let (_t, _s, diags) = run(vec![
            stmt(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("f"),
                return_type: DataType::Integer,
                body: list(vec![var_stmt("x", DataType::Integer)]),
            }),
            stmt(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("f"),
                return_type: DataType::Integer,
                body: list(vec![var_stmt("y", DataType::Integer)]),
            }),
        ]);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert_eq!(diags[0].code.0, diagnostics::SEM0001);
    }

    #[test]
    fn function_two_prototypes_no_sem0001() {
        let proto0 = stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("f"),
            return_type: DataType::Integer,
            body: list(vec![]),
        });
        let proto0_id = proto0.id;
        let (tree, symbols, diags) = run(vec![
            proto0,
            stmt(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("f"),
                return_type: DataType::Integer,
                body: list(vec![]),
            }),
        ]);
        assert!(diags.is_empty(), "{diags:?}");
        let s = find_symbol(&tree, &symbols, NamespaceId::Functions, "f").unwrap();
        assert!(
            s.flags.contains(SymbolFlags::PROTOTYPE),
            "PROTOTYPE flag kept when no definition merges"
        );
        assert_eq!(
            s.declaration, proto0_id,
            "symbol keeps first prototype declaration"
        );
    }

    #[test]
    fn function_definition_then_forward_no_sem0001() {
        let def = stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("f"),
            return_type: DataType::Integer,
            body: list(vec![var_stmt("x", DataType::Integer)]),
        });
        let def_id = def.id;
        let (tree, symbols, diags) = run(vec![
            def,
            stmt(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("f"),
                return_type: DataType::Integer,
                body: list(vec![]), // trailing FORWARD
            }),
        ]);
        assert!(
            diags.iter().all(|d| d.code.0 != diagnostics::SEM0001),
            "definition then FORWARD must not SEM0001: {diags:?}"
        );
        let s = find_symbol(&tree, &symbols, NamespaceId::Functions, "f").unwrap();
        assert_eq!(s.declaration, def_id);
        assert!(!s.flags.contains(SymbolFlags::PROTOTYPE));
    }

    #[test]
    fn function_forward_and_in_super_then_definition_no_sem0001() {
        // WebSpeed/ADM common pattern: FORWARD + IN SUPER + definition.
        let def = stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("getVal"),
            return_type: DataType::Character,
            body: list(vec![param_stmt(
                "s",
                ParameterDirection::Input,
                DataType::Character,
            )]),
        });
        let def_id = def.id;
        let (tree, symbols, diags) = run(vec![
            stmt(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("getVal"),
                return_type: DataType::Character,
                body: list(vec![]), // FORWARD prototype
            }),
            stmt(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("getVal"),
                return_type: DataType::Character,
                body: list(vec![]), // IN SUPER prototype
            }),
            def,
        ]);
        assert!(
            diags.iter().all(|d| d.code.0 != diagnostics::SEM0001),
            "FORWARD + IN SUPER + definition must not SEM0001: {diags:?}"
        );
        let s = find_symbol(&tree, &symbols, NamespaceId::Functions, "getval").unwrap();
        assert_eq!(s.declaration, def_id, "symbol should point at definition");
        assert!(
            !s.flags.contains(SymbolFlags::PROTOTYPE),
            "PROTOTYPE flag cleared after definition merges"
        );
    }

    #[test]
    fn two_methods_same_name_still_sem0001() {
        let (_t, _s, diags) = run(vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("C"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![
                stmt(StatementKind::Method {
                    extent: None,
                    access: AccessModifier::Private,
                    is_static: true,
                    is_abstract: false,
                    is_override: false,
                    is_final: false,
                    return_type: Some(DataType::Character),
                    name: id("m"),
                    parameters: StmtList::EMPTY,
                    body: StmtList::EMPTY,
                }),
                stmt(StatementKind::Method {
                    extent: None,
                    access: AccessModifier::Public,
                    is_static: false,
                    is_abstract: false,
                    is_override: false,
                    is_final: false,
                    return_type: None,
                    name: id("m"),
                    parameters: StmtList::EMPTY,
                    body: StmtList::EMPTY,
                }),
            ]),
        })]);
        assert!(
            diags.iter().any(|d| d.code.0 == diagnostics::SEM0001),
            "two same-name methods must still SEM0001: {diags:?}"
        );
    }

    #[test]
    fn distinct_method_overloads_are_preserved_without_sem0001() {
        let (_tree, symbols, diags) = run(vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("C"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![
                stmt(StatementKind::Method {
                    extent: None,
                    access: AccessModifier::Public,
                    is_static: false,
                    is_abstract: false,
                    is_override: false,
                    is_final: false,
                    return_type: Some(DataType::Integer),
                    name: id("m"),
                    parameters: list(vec![param_stmt(
                        "value",
                        ParameterDirection::Input,
                        DataType::Integer,
                    )]),
                    body: StmtList::EMPTY,
                }),
                stmt(StatementKind::Method {
                    extent: None,
                    access: AccessModifier::Private,
                    is_static: true,
                    is_abstract: false,
                    is_override: false,
                    is_final: false,
                    return_type: Some(DataType::Character),
                    name: id("m"),
                    parameters: list(vec![param_stmt(
                        "value",
                        ParameterDirection::Input,
                        DataType::Character,
                    )]),
                    body: StmtList::EMPTY,
                }),
            ]),
        })]);
        assert!(
            diags.iter().all(|d| d.code.0 != diagnostics::SEM0001),
            "distinct signatures are legal overloads: {diags:?}"
        );
        assert_eq!(
            symbols
                .iter()
                .filter(|(_, symbol)| symbol.name == fold_atom("m"))
                .count(),
            2
        );
    }

    #[test]
    fn builtins_seeded_into_root_scope() {
        let (tree, symbols, _) = run(vec![]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "session").unwrap();
        assert_eq!(s.kind, SymbolKind::BuiltIn);
    }

    #[test]
    fn builtin_name_can_be_redeclared_without_sem0001() {
        // `session` is seeded as a builtin. A variable of that name is no
        // duplicate; the compiler refuses it as a reserved word.
        let (_tree, _symbols, diags) = run(vec![var_stmt("session", DataType::Integer)]);
        let codes: Vec<&str> = diags.iter().map(|d| d.code.0).collect();
        assert_eq!(codes, [diagnostics::SEM0005], "{diags:?}");
    }

    #[test]
    fn dataset_declared_with_shared_flag() {
        let (_tree, symbols, _) = run(vec![stmt(StatementKind::DefineDataset(Box::new(
            DatasetDef {
                name: id("dsFoo"),
                access: None,
                is_static: false,
                is_new_shared: false,
                is_shared: true,
                serializable: false,
                non_serializable: false,
                xml_options: None,
                reference_only: false,
                buffers: vec![],
                data_relations: vec![],
                parent_id_relations: vec![],
                is_new_global_shared: false,
            },
        )))]);
        let (_, s) = symbols
            .iter()
            .find(|(_, s)| s.kind == SymbolKind::Dataset)
            .unwrap();
        assert!(s.flags.contains(SymbolFlags::SHARED));
    }

    // ── SHARED / NEW [GLOBAL] SHARED symbol flags (ast-invariants §12) ──

    fn shared_var(
        name: &str,
        is_shared: bool,
        is_new_shared: bool,
        is_new_global: bool,
    ) -> Statement {
        stmt(StatementKind::VariableDeclaration {
            access: None,
            is_static: false,
            name: id(name),
            type_source: TypeSource::Explicit(DataType::Integer),
            initial_value: None,
            no_undo: false,
            extent: None,
            is_new_shared,
            is_shared,
            is_new_global_shared: is_new_global,
        })
    }

    #[test]
    fn shared_variable_has_shared_flag() {
        let (tree, symbols, _) = run(vec![shared_var("x", true, false, false)]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "x").unwrap();
        assert!(s.flags.contains(SymbolFlags::SHARED));
        assert!(!s.flags.contains(SymbolFlags::NEW_SHARED));
        assert!(!s.flags.contains(SymbolFlags::NEW_GLOBAL_SHARED));
    }

    #[test]
    fn new_shared_variable_has_new_shared_flag() {
        let (tree, symbols, _) = run(vec![shared_var("y", false, true, false)]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "y").unwrap();
        assert!(s.flags.contains(SymbolFlags::NEW_SHARED));
        assert!(!s.flags.contains(SymbolFlags::SHARED));
        assert!(!s.flags.contains(SymbolFlags::NEW_GLOBAL_SHARED));
    }

    #[test]
    fn new_global_shared_variable_has_new_global_shared_flag() {
        let (tree, symbols, _) = run(vec![shared_var("z", false, false, true)]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "z").unwrap();
        assert!(s.flags.contains(SymbolFlags::NEW_GLOBAL_SHARED));
        assert!(!s.flags.contains(SymbolFlags::SHARED));
        assert!(!s.flags.contains(SymbolFlags::NEW_SHARED));
    }

    #[test]
    fn plain_variable_has_empty_flags() {
        let (tree, symbols, _) = run(vec![shared_var("n", false, false, false)]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "n").unwrap();
        assert!(!s.flags.contains(SymbolFlags::SHARED));
        assert!(!s.flags.contains(SymbolFlags::NEW_SHARED));
        assert!(!s.flags.contains(SymbolFlags::NEW_GLOBAL_SHARED));
    }

    #[test]
    fn shared_temp_table_has_shared_flag() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineTempTable(Box::new(
            TempTableDef {
                access: None,
                is_static: false,
                name: id("tt"),
                no_undo: false,
                like_table: None,
                validate: false,
                use_indexes: vec![],
                fields: vec![],
                indexes: vec![],
                xml_options: None,
                is_new_shared: false,
                is_shared: true,
                is_new_global_shared: false,
            },
        )))]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Buffers, "tt").unwrap();
        assert!(s.flags.contains(SymbolFlags::SHARED));
    }

    #[test]
    fn shared_buffer_has_new_shared_flag() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineBuffer {
            access: None,
            is_static: false,
            name: id("b"),
            target: BufferTarget::Table(id("customer")),
            preselect: false,
            label: None,
            xml_options: None,
            is_new_shared: true,
            is_shared: false,
            is_new_global_shared: false,
        })]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Buffers, "b").unwrap();
        assert!(s.flags.contains(SymbolFlags::NEW_SHARED));
        assert!(!s.flags.contains(SymbolFlags::SHARED));
    }

    #[test]
    fn new_global_shared_dataset_has_new_global_shared_flag() {
        // Regression guard for the DefineDataset lockstep retrofit: the GLOBAL
        // form must set NEW_GLOBAL_SHARED and NOT collapse into NEW_SHARED.
        let (_tree, symbols, _) = run(vec![stmt(StatementKind::DefineDataset(Box::new(
            DatasetDef {
                name: id("dsGlobal"),
                access: None,
                is_static: false,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: true,
                serializable: false,
                non_serializable: false,
                xml_options: None,
                reference_only: false,
                buffers: vec![],
                data_relations: vec![],
                parent_id_relations: vec![],
            },
        )))]);
        let (_, s) = symbols
            .iter()
            .find(|(_, s)| s.kind == SymbolKind::Dataset)
            .unwrap();
        assert!(s.flags.contains(SymbolFlags::NEW_GLOBAL_SHARED));
        assert!(!s.flags.contains(SymbolFlags::NEW_SHARED));
    }

    #[test]
    fn data_source_declared() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineDataSource {
            name: id("dsCust"),
            access: None,
            is_static: false,
            query: None,
            source_buffers: vec![],
        })]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "dsCust").unwrap();
        assert_eq!(s.kind, SymbolKind::DataSource);
    }

    #[test]
    fn assign_statement_not_treated_as_declaration() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Assign {
            assignments: oxabl_ast::AssignList::EMPTY,
        })]);
        // Only builtins should be present in root; no symbols introduced.
        let user_count = symbols
            .iter()
            .filter(|(_, s)| s.kind != SymbolKind::BuiltIn)
            .count();
        assert_eq!(user_count, 0);
        assert_eq!(tree.len(), 1);
    }

    #[test]
    fn preproc_if_walks_both_branches() {
        use oxabl_ast::PreprocIf;
        let stmts = vec![stmt(StatementKind::PreprocIf(PreprocIf {
            condition: push_expr(Expression::new(ExpressionKind::Literal(Literal::Boolean(
                BooleanLiteral {
                    span: Span { start: 0, end: 4 },
                    value: true,
                },
            )))),
            then_branch: list(vec![var_stmt("x", DataType::Integer)]),
            elseif_branches: vec![],
            else_branch: Some(list(vec![var_stmt("y", DataType::Character)])),
        }))];
        let (tree, symbols, _) = run(stmts);
        assert!(find_symbol(&tree, &symbols, NamespaceId::Values, "x").is_some());
        assert!(find_symbol(&tree, &symbols, NamespaceId::Values, "y").is_some());
    }

    #[test]
    fn on_ui_event_with_block_opens_trigger_scope() {
        use oxabl_ast::{OnAction, OnEventClause, OnKind};
        let (tree, _s, _d) = run(vec![stmt(StatementKind::On {
            kind: OnKind::UiEvent {
                clauses: vec![OnEventClause {
                    events: vec![id("CHOOSE")],
                    widgets: vec![],
                }],
                anywhere: false,
                action: OnAction::Block(sid(stmt(StatementKind::Block(StmtList::EMPTY)))),
            },
        })]);
        assert!(tree.iter().any(|(_, s)| s.kind() == ScopeKind::Trigger));
    }

    #[test]
    fn trigger_procedure_opens_implicit_scope() {
        use oxabl_ast::{DbTriggerEvent, TriggerReferencing};
        let (tree, _s, _d) = run(vec![stmt(StatementKind::TriggerProcedure(Box::new(
            TriggerProcedureDef {
                event: DbTriggerEvent::Write,
                target: id("Customer"),
                referencing: TriggerReferencing::default(),
                new_value: None,
                old_value_param: None,
            },
        )))]);
        assert!(
            tree.iter()
                .any(|(_, s)| s.kind() == ScopeKind::TriggerProcedure)
        );
    }

    #[test]
    fn if_else_bodies_do_not_open_new_scopes() {
        // Per plan: control-flow-only statements don't introduce lexical
        // scopes. Declarations inside an IF/THEN body land in the
        // enclosing scope.
        let (tree, symbols, _) = run(vec![stmt(StatementKind::If {
            condition: push_expr(Expression::new(ExpressionKind::Literal(Literal::Boolean(
                BooleanLiteral {
                    span: Span { start: 0, end: 4 },
                    value: true,
                },
            )))),
            then_branch: sid(var_stmt("in_then", DataType::Integer)),
            else_branch: Some(sid(var_stmt("in_else", DataType::Integer))),
        })]);
        assert!(find_symbol(&tree, &symbols, NamespaceId::Values, "in_then").is_some());
        assert!(find_symbol(&tree, &symbols, NamespaceId::Values, "in_else").is_some());
        // Root scope + any scopes we *did* create (none from IF).
        assert_eq!(tree.len(), 1);
    }

    #[test]
    fn function_symbol_and_body_scope_distinct() {
        let (tree, _s, _d) = run(vec![stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("f"),
            return_type: DataType::Integer,
            body: list(vec![var_stmt("local", DataType::Integer)]),
        })]);
        // Function scope exists; `local` must be inside it.
        let fn_scope = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Function)
            .unwrap()
            .1;
        assert!(
            fn_scope
                .get_in(
                    NamespaceId::Values,
                    tree.names().lookup("local").expect("a declared name")
                )
                .is_some()
        );
    }

    #[test]
    fn two_functions_distinct_symbols() {
        let (tree, symbols, _) = run(vec![
            stmt(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("f1"),
                return_type: DataType::Integer,
                body: list(vec![]),
            }),
            stmt(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("f2"),
                return_type: DataType::Integer,
                body: list(vec![]),
            }),
        ]);
        assert!(find_symbol(&tree, &symbols, NamespaceId::Functions, "f1").is_some());
        assert!(find_symbol(&tree, &symbols, NamespaceId::Functions, "f2").is_some());
    }

    #[test]
    fn variable_no_undo_flag_not_tracked_on_symbol_yet() {
        // NO_UNDO flag on variables is not currently wired from the AST —
        // this test pins the current behaviour so a future wiring doesn't
        // silently break. Parameters do carry NO_UNDO already.
        let (tree, symbols, _) = run(vec![var_stmt("x", DataType::Integer)]);
        let s = find_symbol(&tree, &symbols, NamespaceId::Values, "x").unwrap();
        assert!(!s.flags.contains(SymbolFlags::NO_UNDO));
    }

    #[test]
    fn nested_classes_open_nested_class_scopes() {
        let (tree, _s, _d) = run(vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("Outer"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![stmt(StatementKind::Method {
                extent: None,
                access: AccessModifier::Public,
                is_static: false,
                is_abstract: false,
                is_override: false,
                is_final: false,
                return_type: None,
                name: id("m"),
                parameters: list(vec![param_stmt(
                    "arg",
                    ParameterDirection::Input,
                    DataType::Integer,
                )]),
                body: list(vec![var_stmt("local", DataType::Character)]),
            })]),
        })]);
        // Method scope holds both the parameter and the local.
        let method = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Method)
            .unwrap()
            .1;
        assert!(
            method
                .get_in(
                    NamespaceId::Values,
                    tree.names().lookup("arg").expect("a declared name")
                )
                .is_some()
        );
        assert!(
            method
                .get_in(
                    NamespaceId::Values,
                    tree.names().lookup("local").expect("a declared name")
                )
                .is_some()
        );
    }

    #[test]
    fn method_abstract_flag_tracked() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("A"),
            inherits: None,
            implements: vec![],
            is_abstract: true,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![stmt(StatementKind::Method {
                extent: None,
                access: AccessModifier::Public,
                is_static: false,
                is_abstract: true,
                is_override: false,
                is_final: false,
                return_type: None,
                name: id("m"),
                parameters: StmtList::EMPTY,
                body: StmtList::EMPTY,
            })]),
        })]);
        let class_scope = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Class)
            .unwrap();
        let m = class_scope
            .1
            .get_in(
                NamespaceId::Functions,
                tree.names().lookup("m").expect("a declared name"),
            )
            .unwrap();
        assert!(symbols.get(m).flags.contains(SymbolFlags::ABSTRACT));
    }

    #[test]
    fn method_override_flag_tracked() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("A"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![stmt(StatementKind::Method {
                extent: None,
                access: AccessModifier::Public,
                is_static: false,
                is_abstract: false,
                is_override: true,
                is_final: false,
                return_type: None,
                name: id("m"),
                parameters: StmtList::EMPTY,
                body: StmtList::EMPTY,
            })]),
        })]);
        let class_scope = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Class)
            .unwrap();
        let m = class_scope
            .1
            .get_in(
                NamespaceId::Functions,
                tree.names().lookup("m").expect("a declared name"),
            )
            .unwrap();
        assert!(symbols.get(m).flags.contains(SymbolFlags::OVERRIDE));
    }

    #[test]
    fn static_class_member_carries_static_flag() {
        let (tree, symbols, _) = run(vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("U"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![stmt(StatementKind::Property(Box::new(PropertyDef {
                extent: None,
                access: AccessModifier::Public,
                is_static: true,
                is_abstract: false,
                name: id("Count"),
                data_type: DataType::Integer,
                no_undo: true,
                get_body: Some(StmtList::EMPTY),
                set_body: Some(StmtList::EMPTY),
                get_parameters: StmtList::EMPTY,
                set_parameters: StmtList::EMPTY,
                get_span: None,
                set_span: None,
            })))]),
        })]);
        let class_scope = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Class)
            .unwrap()
            .1;
        let p = class_scope
            .get_in(
                NamespaceId::Values,
                tree.names().lookup("count").expect("a declared name"),
            )
            .unwrap();
        assert!(symbols.get(p).flags.contains(SymbolFlags::STATIC));
        assert!(symbols.get(p).flags.contains(SymbolFlags::NO_UNDO));
    }

    #[test]
    fn handle_parameter_typed_as_handle() {
        use oxabl_ast::{HandleParamKind, HandlePassingOptions};
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineParameter {
            direction: ParameterDirection::Input,
            param_type: ParameterType::Handle {
                kind: HandleParamKind::Table,
                name: id("h"),
                passing: HandlePassingOptions::default(),
            },
        })]);
        let h = find_symbol(&tree, &symbols, NamespaceId::Values, "h").unwrap();
        assert_eq!(
            h.data_type,
            Some(ResolvedType::Primitive(crate::PrimitiveTy::Handle))
        );
    }

    /// Declare one handle-shaped parameter named `tt` and hand back its symbol,
    /// so the `PARAM_TABLE_LIKE` cases below differ only by `HandleParamKind`.
    fn handle_param_symbol(kind: HandleParamKind) -> Symbol {
        use oxabl_ast::HandlePassingOptions;
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineParameter {
            direction: ParameterDirection::Input,
            param_type: ParameterType::Handle {
                kind,
                name: id("tt"),
                passing: HandlePassingOptions::default(),
            },
        })]);
        find_symbol(&tree, &symbols, NamespaceId::Values, "tt")
            .unwrap()
            .clone()
    }

    #[test]
    fn table_for_parameter_is_marked_table_like() {
        let tt = handle_param_symbol(HandleParamKind::Table);
        assert!(tt.flags.contains(SymbolFlags::PARAM_TABLE_LIKE));
        // The flag adds a fact; it must not re-model the declaration.
        assert_eq!(tt.kind, SymbolKind::Parameter);
        assert_eq!(tt.namespace, NamespaceId::Values);
        assert_eq!(
            tt.data_type,
            Some(ResolvedType::Primitive(crate::PrimitiveTy::Handle))
        );
    }

    #[test]
    fn dataset_for_parameter_is_marked_table_like() {
        assert!(
            handle_param_symbol(HandleParamKind::Dataset)
                .flags
                .contains(SymbolFlags::PARAM_TABLE_LIKE)
        );
    }

    #[test]
    fn table_handle_parameter_is_not_marked_table_like() {
        // `TABLE-HANDLE h` names a genuine handle value: reads land on this
        // symbol, so its own read_count is meaningful and must not be bypassed.
        assert!(
            !handle_param_symbol(HandleParamKind::TableHandle)
                .flags
                .contains(SymbolFlags::PARAM_TABLE_LIKE)
        );
    }

    #[test]
    fn dataset_handle_parameter_is_not_marked_table_like() {
        assert!(
            !handle_param_symbol(HandleParamKind::DatasetHandle)
                .flags
                .contains(SymbolFlags::PARAM_TABLE_LIKE)
        );
    }

    #[test]
    fn plain_handle_parameter_is_not_marked_table_like() {
        // Proves the flag is not a proxy for "typed HANDLE" — blanket-exempting
        // every HANDLE parameter would discard real unused-parameter findings.
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineParameter {
            direction: ParameterDirection::Input,
            param_type: ParameterType::Variable {
                name: id("h"),
                type_source: TypeSource::Explicit(DataType::Handle),
                no_undo: false,
                extent: None,
            },
        })]);
        let h = find_symbol(&tree, &symbols, NamespaceId::Values, "h").unwrap();
        assert_eq!(
            h.data_type,
            Some(ResolvedType::Primitive(crate::PrimitiveTy::Handle))
        );
        assert!(!h.flags.contains(SymbolFlags::PARAM_TABLE_LIKE));
    }

    #[test]
    fn buffer_parameter_stays_a_buffer_without_the_flag() {
        // Characterization: `DEFINE PARAMETER BUFFER b FOR t` is already immune
        // to LINT0002 because it declares `Buffer`, not `Parameter`. Pinned so
        // the redirect work does not need to touch it.
        let (tree, symbols, _) = run(vec![stmt(StatementKind::DefineParameter {
            direction: ParameterDirection::Input,
            param_type: ParameterType::Buffer {
                name: id("b"),
                target: id("t"),
            },
        })]);
        assert!(find_symbol(&tree, &symbols, NamespaceId::Values, "b").is_none());
        let b = find_symbol(&tree, &symbols, NamespaceId::Buffers, "b").unwrap();
        assert_eq!(b.kind, SymbolKind::Buffer);
        assert!(!b.flags.contains(SymbolFlags::PARAM_TABLE_LIKE));
    }

    #[test]
    fn diagnostic_label_points_to_prior_declaration() {
        let (_t, _s, diags) = run(vec![
            var_stmt("dup", DataType::Integer),
            var_stmt("dup", DataType::Integer),
        ]);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].labels.len(), 1);
    }

    // =======================================================================
    // Resolve pass
    // =======================================================================
    //
    // Tests below exercise `resolve_pass` — Phase 4a of the semantic layer
    // plan. They construct small AST fragments with explicit NodeIds (so the
    // `references` side table has distinct keys), run both passes, and
    // inspect `references`, `symbols`, and `types`.

    use oxabl_ast::{
        AssignPair, CreateTarget, OnAction, OnKind, PreprocIf, RunArgument, RunTarget,
    };
    use std::sync::atomic::{AtomicU32, Ordering};

    /// Monotonic source of distinct `NodeId`s for test-authored AST. Starts
    /// at 1 so that `NodeId::from_u32(0)` / `PROGRAM` stay reserved.
    fn next_nid() -> NodeId {
        static COUNTER: AtomicU32 = AtomicU32::new(1);
        NodeId::from_u32(COUNTER.fetch_add(1, Ordering::Relaxed))
    }

    fn stmt_n(kind: StatementKind) -> Statement {
        Statement::with_id(next_nid(), oxabl_ast::Span::DUMMY, kind)
    }

    fn expr_n(kind: ExpressionKind) -> ExprId {
        push_expr(Expression::with_id(
            next_nid(),
            oxabl_ast::Span::DUMMY,
            kind,
        ))
    }

    fn id_expr(name: &str) -> ExprId {
        expr_n(ExpressionKind::Identifier(id(name)))
    }

    fn int_lit(v: i64) -> ExprId {
        expr_n(ExpressionKind::Literal(Literal::Integer(IntegerLiteral {
            span: Span { start: 0, end: 0 },
            value: v,
        })))
    }

    fn var_stmt_n(name: &str, ty: DataType) -> Statement {
        stmt_n(StatementKind::VariableDeclaration {
            access: None,
            is_static: false,
            name: id(name),
            type_source: TypeSource::Explicit(ty),
            initial_value: None,
            no_undo: false,
            extent: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })
    }

    fn var_stmt_with_init(name: &str, ty: DataType, init: ExprId) -> Statement {
        stmt_n(StatementKind::VariableDeclaration {
            access: None,
            is_static: false,
            name: id(name),
            type_source: TypeSource::Explicit(ty),
            initial_value: Some(init),
            no_undo: false,
            extent: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })
    }

    fn run_full(
        stmts: &[Statement],
    ) -> (
        ScopeTree,
        SymbolTable,
        NodeIndexVec<Resolution>,
        NodeIndexVec<ResolvedType>,
    ) {
        let schema = Schema::empty();
        let program = prog(stmts);
        with_ctx("", &schema, |ctx| {
            let (tree, mut symbols, _diags, rev) = declare_pass(program, ctx);
            let (refs, types, _rd, _lookups) = resolve_pass(program, ctx, &tree, &mut symbols, rev);
            (tree, symbols, refs, types)
        })
    }

    fn run_full_with_schema_loaded(
        stmts: &[Statement],
        schema_loaded: bool,
    ) -> (
        ScopeTree,
        SymbolTable,
        NodeIndexVec<Resolution>,
        NodeIndexVec<ResolvedType>,
    ) {
        let schema = Schema::empty();
        let program = prog(stmts);
        TEST_POOLS.with(|p| {
            let pools = p.borrow();
            let mut ctx = AnalysisContext::new(FileId::UNKNOWN, "", &schema, &pools);
            ctx.schema_loaded = schema_loaded;
            let (tree, mut symbols, _diags, rev) = declare_pass(program, &ctx);
            let (refs, types, _rd, _lookups) =
                resolve_pass(program, &ctx, &tree, &mut symbols, rev);
            (tree, symbols, refs, types)
        })
    }

    // ---- Schema-backed resolution harness --------------------------------

    use oxabl_schema::test_support::customer_schema as test_schema;

    /// Run declare + resolve against a real loaded schema. Callers that
    /// need check-pass expression types use [`run_analyze_with_schema`].
    fn run_full_with_schema(
        stmts: &[Statement],
        schema: &Schema,
    ) -> (
        ScopeTree,
        SymbolTable,
        NodeIndexVec<Resolution>,
        NodeIndexVec<ResolvedType>,
    ) {
        let program = prog(stmts);
        with_ctx("", schema, |ctx| {
            let (tree, mut symbols, _diags, rev) = declare_pass(program, ctx);
            let (refs, types, _rd, _lookups) = resolve_pass(program, ctx, &tree, &mut symbols, rev);
            (tree, symbols, refs, types)
        })
    }

    /// Full `analyze_file` (declare + resolve + check) against a loaded
    /// schema — used when a test asserts on check-pass expression types.
    fn run_analyze_with_schema(stmts: &[Statement], schema: &Schema) -> crate::Semantic {
        let program = prog(stmts);
        with_ctx("", schema, |ctx| crate::analyze_file(program, ctx))
    }

    fn resolution_of(refs: &NodeIndexVec<Resolution>, id: NodeId) -> &Resolution {
        refs.get(id)
            .unwrap_or_else(|| panic!("expected reference at NodeId {id:?}"))
    }

    // ---- Bare-identifier resolution --------------------------------------

    #[test]
    fn resolve_bare_identifier_resolves_to_local_variable() {
        let use_x = id_expr("x");
        let use_id = expr_nid(use_x);
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            stmt_n(StatementKind::ExpressionStatement(use_x)),
        ];
        let (tree, symbols, refs, _types) = run_full(&stmts);
        let expected = tree
            .resolve_name(ScopeId::ROOT, NamespaceId::Values, "x")
            .unwrap();
        assert_eq!(
            resolution_of(&refs, use_id),
            &Resolution::Resolved(expected)
        );
        assert_eq!(symbols.get(expected).read_count, 1);
    }

    #[test]
    fn resolve_undefined_identifier_is_not_in_scope() {
        let ghost = id_expr("ghost");
        let gid = expr_nid(ghost);
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(ghost))];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert_eq!(
            resolution_of(&refs, gid),
            &Resolution::Unresolved {
                name: fold_atom("ghost"),
                reason: UnresolvedReason::NotInScope,
            }
        );
    }

    #[test]
    fn resolve_bare_identifier_is_case_insensitive() {
        let use_x = id_expr("MyVar");
        let use_id = expr_nid(use_x);
        let stmts = vec![
            var_stmt_n("myvar", DataType::Character),
            stmt_n(StatementKind::ExpressionStatement(use_x)),
        ];
        let (_tree, _symbols, refs, _types) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, use_id),
            Resolution::Resolved(_)
        ));
    }

    // ---- Scope walking ---------------------------------------------------

    #[test]
    fn resolve_sees_outer_variable_from_inner_block() {
        let inner_use = id_expr("outer");
        let use_id = expr_nid(inner_use);
        let do_block = stmt_n(StatementKind::Do {
            loop_var: None,
            from: None,
            to: None,
            by: None,
            while_condition: None,
            transaction: false,
            on_actions: ExprList::EMPTY,
            records: Default::default(),
            body: list(vec![stmt_n(StatementKind::ExpressionStatement(inner_use))]),
        });
        let stmts = vec![var_stmt_n("outer", DataType::Integer), do_block];
        let (_tree, symbols, refs, _) = run_full(&stmts);
        match resolution_of(&refs, use_id) {
            Resolution::Resolved(sym) => {
                assert_eq!(symbols.get(*sym).name, fold_atom("outer"));
            }
            other => panic!("expected resolved, got {other:?}"),
        }
    }

    #[test]
    fn do_loop_counter_reuses_outer_variable_not_a_shadow() {
        // Outer `x`, and `DO x = 1 TO 3:` — ABL never implicitly declares a
        // loop counter; it reuses the existing `x`. So the counter must NOT
        // mint a block-scoped shadow, and a use of `x` inside the body
        // resolves to the outer variable (its declared type). Minting an
        // implicit integer shadow here was the #83 false positive: it left the
        // real `x` looking unused. (This test previously asserted the shadow
        // behavior; corrected to ABL semantics.)
        let block_use = id_expr("x");
        let use_id = expr_nid(block_use);
        let do_block = stmt_n(StatementKind::Do {
            loop_var: Some(id("x")),
            from: Some(int_lit(1)),
            to: Some(int_lit(3)),
            by: None,
            while_condition: None,
            transaction: false,
            on_actions: ExprList::EMPTY,
            records: Default::default(),
            body: list(vec![stmt_n(StatementKind::ExpressionStatement(block_use))]),
        });
        let stmts = vec![var_stmt_n("x", DataType::Character), do_block];
        let (tree, symbols, refs, _) = run_full(&stmts);
        let Resolution::Resolved(sym) = resolution_of(&refs, use_id) else {
            panic!("expected resolved");
        };
        // No block-scope shadow of `x`.
        let block = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Block)
            .unwrap()
            .1;
        assert!(
            block
                .get_in(
                    NamespaceId::Values,
                    tree.names().lookup("x").expect("a declared name")
                )
                .is_none(),
            "counter must not mint a block-scope shadow"
        );
        // The body use binds to the single, outer `x` (its Character type).
        assert_eq!(symbols.get(*sym).name, fold_atom("x"));
        assert_eq!(
            symbols.get(*sym).data_type,
            Some(ResolvedType::Primitive(crate::PrimitiveTy::Character))
        );
        let x_count = symbols
            .iter()
            .filter(|(_, s)| s.name == fold_atom("x") && s.kind == SymbolKind::Variable)
            .count();
        assert_eq!(x_count, 1, "expected exactly one `x` variable");
    }

    #[test]
    fn resolve_variable_shadows_builtin() {
        let use_session = id_expr("session");
        let use_id = expr_nid(use_session);
        let stmts = vec![
            var_stmt_n("session", DataType::Integer),
            stmt_n(StatementKind::ExpressionStatement(use_session)),
        ];
        let (_tree, symbols, refs, _) = run_full(&stmts);
        let Resolution::Resolved(sym) = resolution_of(&refs, use_id) else {
            panic!("expected resolved");
        };
        // Must resolve to the user variable, not the BuiltIn.
        assert_eq!(symbols.get(*sym).kind, SymbolKind::Variable);
    }

    #[test]
    fn resolve_builtin_session_when_not_shadowed() {
        let use_session = id_expr("session");
        let use_id = expr_nid(use_session);
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(use_session))];
        let (_tree, symbols, refs, _) = run_full(&stmts);
        let Resolution::Resolved(sym) = resolution_of(&refs, use_id) else {
            panic!("expected resolved");
        };
        assert_eq!(symbols.get(*sym).kind, SymbolKind::BuiltIn);
    }

    // ---- Function calls --------------------------------------------------

    #[test]
    fn resolve_function_call_to_user_function() {
        let call = expr_n(ExpressionKind::FunctionCall {
            name: id("calc"),
            arguments: ExprList::EMPTY,
        });
        let call_id = expr_nid(call);
        let stmts = vec![
            stmt_n(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("calc"),
                return_type: DataType::Integer,
                body: list(vec![]),
            }),
            stmt_n(StatementKind::ExpressionStatement(call)),
        ];
        let (_t, symbols, refs, _) = run_full(&stmts);
        let Resolution::Resolved(sym) = resolution_of(&refs, call_id) else {
            panic!("expected resolved");
        };
        assert_eq!(symbols.get(*sym).name, fold_atom("calc"));
    }

    #[test]
    fn resolve_function_call_unknown_is_not_in_scope() {
        let call = expr_n(ExpressionKind::FunctionCall {
            name: id("nope"),
            arguments: ExprList::EMPTY,
        });
        let call_id = expr_nid(call);
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(call))];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert_eq!(
            resolution_of(&refs, call_id),
            &Resolution::Unresolved {
                name: fold_atom("nope"),
                reason: UnresolvedReason::NotInScope,
            }
        );
    }

    #[test]
    fn resolve_function_call_arguments_recurse() {
        let arg = id_expr("a");
        let arg_id = expr_nid(arg);
        let call = expr_n(ExpressionKind::FunctionCall {
            name: id("calc"),
            arguments: push_list(&[arg]),
        });
        let stmts = vec![
            stmt_n(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("calc"),
                return_type: DataType::Integer,
                body: list(vec![]),
            }),
            var_stmt_n("a", DataType::Integer),
            stmt_n(StatementKind::ExpressionStatement(call)),
        ];
        let (_t, symbols, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, arg_id),
            Resolution::Resolved(_)
        ));
        let a = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("a") && s.kind == SymbolKind::Variable)
            .unwrap()
            .0;
        assert_eq!(symbols.get(a).read_count, 1);
    }

    // ---- NEW / class lookups --------------------------------------------

    #[test]
    fn resolve_new_class_local_resolves_to_type() {
        let new_expr = expr_n(ExpressionKind::New {
            type_arguments: None,
            class_name: push_name("Foo"),
            arguments: ExprList::EMPTY,
        });
        let new_id = expr_nid(new_expr);
        let stmts = vec![
            stmt_n(StatementKind::Class {
                type_parameters: None,
                supertype_arguments: None,
                name: id("Foo"),
                inherits: None,
                implements: vec![],
                is_abstract: false,
                is_final: false,
                use_widget_pool: false,
                body: list(vec![]),
            }),
            stmt_n(StatementKind::ExpressionStatement(new_expr)),
        ];
        let (_t, symbols, refs, _) = run_full(&stmts);
        let Resolution::Resolved(sym) = resolution_of(&refs, new_id) else {
            panic!("expected resolved");
        };
        assert_eq!(symbols.get(*sym).kind, SymbolKind::Class);
    }

    #[test]
    fn resolve_new_class_unknown_is_external() {
        let new_expr = expr_n(ExpressionKind::New {
            type_arguments: None,
            class_name: push_name("Nope"),
            arguments: ExprList::EMPTY,
        });
        let new_id = expr_nid(new_expr);
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(new_expr))];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert_eq!(
            resolution_of(&refs, new_id),
            &Resolution::Unresolved {
                name: fold_atom("nope"),
                reason: UnresolvedReason::External,
            }
        );
    }

    // ---- Buffers / CAN-FIND ---------------------------------------------

    #[test]
    fn resolve_can_find_buffer_resolves() {
        let cf = expr_n(ExpressionKind::CanFind {
            find_type: oxabl_ast::FindType::First,
            buffer: id("bCust"),
            where_clause: None,
            lock_type: LockType::NoLock,
            no_error: false,
        });
        let cf_id = expr_nid(cf);
        let stmts = vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("bCust"),
                target: BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::ExpressionStatement(cf)),
        ];
        let (_t, symbols, refs, _) = run_full(&stmts);
        let Resolution::Resolved(sym) = resolution_of(&refs, cf_id) else {
            panic!("expected resolved");
        };
        assert_eq!(symbols.get(*sym).kind, SymbolKind::Buffer);
    }

    fn can_find_ghost() -> (Vec<Statement>, NodeId) {
        let cf = expr_n(ExpressionKind::CanFind {
            find_type: oxabl_ast::FindType::First,
            buffer: id("ghost"),
            where_clause: None,
            lock_type: LockType::NoLock,
            no_error: false,
        });
        let cf_id = expr_nid(cf);
        (vec![stmt_n(StatementKind::ExpressionStatement(cf))], cf_id)
    }

    #[test]
    fn resolve_can_find_unknown_buffer_under_a_schema_is_not_in_scope() {
        let (stmts, cf_id) = can_find_ghost();
        let schema = test_schema();
        let (_t, _s, refs, _) = run_full_with_schema(&stmts, &schema);
        assert!(matches!(
            resolution_of(&refs, cf_id),
            Resolution::Unresolved {
                reason: UnresolvedReason::NotInScope,
                ..
            }
        ));
    }

    #[test]
    fn resolve_can_find_unknown_buffer_without_a_schema_is_no_schema() {
        let (stmts, cf_id) = can_find_ghost();
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, cf_id),
            Resolution::Unresolved {
                reason: UnresolvedReason::NoSchema,
                ..
            }
        ));
    }

    // ---- Field access / schema ------------------------------------------

    #[test]
    fn resolve_field_access_no_schema_loaded_is_no_schema() {
        let qualifier = id_expr("Customer");
        let qual_id = expr_nid(qualifier);
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier,
            field: id("CustNum"),
        });
        let fa_id = expr_nid(fa);
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(fa))];
        let (_t, _s, refs, _) = run_full_with_schema_loaded(&stmts, false);
        // Both qualifier and composite are Unresolved NoSchema.
        assert!(matches!(
            resolution_of(&refs, qual_id),
            Resolution::Unresolved {
                reason: UnresolvedReason::NoSchema,
                ..
            }
        ));
        assert!(matches!(
            resolution_of(&refs, fa_id),
            Resolution::Unresolved {
                reason: UnresolvedReason::NoSchema,
                ..
            }
        ));
    }

    #[test]
    fn resolve_field_access_schema_loaded_unknown_qualifier_is_not_in_scope() {
        let qualifier = id_expr("Customer");
        let qual_id = expr_nid(qualifier);
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier,
            field: id("CustNum"),
        });
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(fa))];
        let (_t, _s, refs, _) = run_full_with_schema_loaded(&stmts, true);
        assert!(matches!(
            resolution_of(&refs, qual_id),
            Resolution::Unresolved {
                reason: UnresolvedReason::NotInScope,
                ..
            }
        ));
    }

    #[test]
    fn resolve_field_access_resolves_local_buffer_qualifier() {
        let qualifier = id_expr("bCust");
        let qual_id = expr_nid(qualifier);
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier,
            field: id("CustNum"),
        });
        let fa_id = expr_nid(fa);
        let stmts = vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("bCust"),
                target: BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::ExpressionStatement(fa)),
        ];
        // Empty schema with the loaded flag forced: `Customer` is not in the
        // schema, so the buffer has no `table_id` link and the field keeps
        // the legacy `External` resolution.
        let (_t, symbols, refs, _) = run_full_with_schema_loaded(&stmts, true);
        let Resolution::Resolved(sym) = resolution_of(&refs, qual_id) else {
            panic!("qualifier should resolve to buffer");
        };
        assert_eq!(symbols.get(*sym).kind, SymbolKind::Buffer);
        assert_eq!(symbols.get(*sym).table_id, None);
        assert!(matches!(
            resolution_of(&refs, fa_id),
            Resolution::Unresolved {
                reason: UnresolvedReason::External,
                ..
            }
        ));
    }

    // ---- Schema-backed resolution (real loaded schema) ------------------

    /// `DEFINE BUFFER bCust FOR Customer.` under a loaded schema.
    fn buffer_customer_stmts(field_name: &str) -> (Vec<Statement>, NodeId, NodeId) {
        let qualifier = id_expr("bCust");
        let qual_id = expr_nid(qualifier);
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier,
            field: id(field_name),
        });
        let fa_id = expr_nid(fa);
        (
            vec![
                stmt_n(StatementKind::DefineBuffer {
                    access: None,
                    is_static: false,
                    name: id("bCust"),
                    target: BufferTarget::Table(id("Customer")),
                    preselect: false,
                    label: None,
                    xml_options: None,
                    is_new_shared: false,
                    is_shared: false,
                    is_new_global_shared: false,
                }),
                stmt_n(StatementKind::ExpressionStatement(fa)),
            ],
            qual_id,
            fa_id,
        )
    }

    #[test]
    fn declare_buffer_links_schema_table_id() {
        let schema = test_schema();
        let (stmts, _, _) = buffer_customer_stmts("CustNum");
        let program = prog(&stmts);
        let (tree, symbols, _d, _rev) = with_ctx("", &schema, |ctx| declare_pass(program, ctx));
        let bsym = tree
            .resolve_name(ScopeId::ROOT, NamespaceId::Buffers, "bcust")
            .expect("buffer declared");
        assert_eq!(
            symbols.get(bsym).table_id,
            schema.table_id(&fold_atom("customer"))
        );
    }

    #[test]
    fn declare_buffer_for_missing_table_is_none() {
        let schema = test_schema();
        let stmts = vec![stmt_n(StatementKind::DefineBuffer {
            access: None,
            is_static: false,
            name: id("b"),
            target: BufferTarget::Table(id("Ghost")),
            preselect: false,
            label: None,
            xml_options: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })];
        let program = prog(&stmts);
        let (tree, symbols, _d, _rev) = with_ctx("", &schema, |ctx| declare_pass(program, ctx));
        let bsym = tree
            .resolve_name(ScopeId::ROOT, NamespaceId::Buffers, "b")
            .expect("buffer declared");
        assert_eq!(symbols.get(bsym).table_id, None);
    }

    #[test]
    fn declare_buffer_for_temp_table_is_none() {
        let schema = test_schema();
        let stmts = vec![stmt_n(StatementKind::DefineBuffer {
            access: None,
            is_static: false,
            name: id("b"),
            target: BufferTarget::TempTable(id("tt")),
            preselect: false,
            label: None,
            xml_options: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })];
        let program = prog(&stmts);
        let (tree, symbols, _d, _rev) = with_ctx("", &schema, |ctx| declare_pass(program, ctx));
        let bsym = tree
            .resolve_name(ScopeId::ROOT, NamespaceId::Buffers, "b")
            .expect("buffer declared");
        assert_eq!(symbols.get(bsym).table_id, None);
    }

    #[test]
    fn for_each_implicit_buffer_links_table_id() {
        let schema = test_schema();
        let stmts = vec![stmt_n(StatementKind::ForEach {
            buffer: id("Customer"),
            of_relation: None,
            where_clause: None,
            lock_type: LockType::NoLock,
            on_actions: ExprList::EMPTY,
            joins: Default::default(),
            body: list(vec![]),
        })];
        let program = prog(&stmts);
        let (tree, symbols, _d, _rev) = with_ctx("", &schema, |ctx| declare_pass(program, ctx));
        let block = tree
            .iter()
            .find(|(_, s)| s.kind() == ScopeKind::Block)
            .expect("block scope")
            .1;
        let bsym = block
            .get_in(
                NamespaceId::Buffers,
                tree.names().lookup("customer").expect("a declared name"),
            )
            .expect("implicit buffer");
        assert_eq!(
            symbols.get(bsym).table_id,
            schema.table_id(&fold_atom("customer"))
        );
    }

    #[test]
    fn unqualified_table_name_resolves_via_schema() {
        // Bare `Customer` as a standalone reference (e.g. the argument of
        // `AVAILABLE(Customer)`): no local buffer, schema loaded → resolves
        // to a synthesized default-buffer symbol carrying the table link.
        let schema = test_schema();
        let use_c = id_expr("Customer");
        let use_id = expr_nid(use_c);
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(use_c))];
        let (_t, symbols, refs, _) = run_full_with_schema(&stmts, &schema);
        let Resolution::Resolved(sym) = resolution_of(&refs, use_id) else {
            panic!("bare table name should resolve via schema");
        };
        let s = symbols.get(*sym);
        assert_eq!(s.kind, SymbolKind::Buffer);
        assert_eq!(s.table_id, schema.table_id(&fold_atom("customer")));
        assert_eq!(s.declaration, NodeId::DUMMY);
        assert_eq!(s.read_count, 1);
    }

    #[test]
    fn bare_field_access_qualifier_resolves_via_schema() {
        // CRITICAL-fix guard: `Customer.Name` with NO `DEFINE BUFFER`,
        // schema loaded. The qualifier must resolve (no LINT0001) and the
        // field must resolve with its schema type (no LINT0003).
        let schema = test_schema();
        let qualifier = id_expr("Customer");
        let qual_id = expr_nid(qualifier);
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier,
            field: id("Name"),
        });
        let fa_id = expr_nid(fa);
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(fa))];
        let sem = run_analyze_with_schema(&stmts, &schema);

        let Resolution::Resolved(qsym) = resolution_of(&sem.references, qual_id) else {
            panic!("qualifier should resolve to synthesized default buffer");
        };
        assert_eq!(
            sem.symbols.get(*qsym).table_id,
            schema.table_id(&fold_atom("customer"))
        );

        let Resolution::Resolved(fsym) = resolution_of(&sem.references, fa_id) else {
            panic!("field should resolve via schema");
        };
        assert_eq!(sem.symbols.get(*fsym).kind, SymbolKind::Field);
        assert_eq!(
            sem.symbols.get(*fsym).data_type,
            Some(ResolvedType::Primitive(crate::PrimitiveTy::Character))
        );
        // The check pass types the field-access node from the schema field.
        assert_eq!(
            sem.types.get(fa_id),
            Some(&ResolvedType::Primitive(crate::PrimitiveTy::Character))
        );
    }

    #[test]
    fn field_access_valid_field_resolves_and_types() {
        let schema = test_schema();
        let (stmts, qual_id, fa_id) = buffer_customer_stmts("CustNum");
        let sem = run_analyze_with_schema(&stmts, &schema);

        let Resolution::Resolved(qsym) = resolution_of(&sem.references, qual_id) else {
            panic!("qualifier should resolve to the DEFINE BUFFER symbol");
        };
        assert_eq!(
            sem.symbols.get(*qsym).table_id,
            schema.table_id(&fold_atom("customer"))
        );

        let Resolution::Resolved(fsym) = resolution_of(&sem.references, fa_id) else {
            panic!("valid field should resolve");
        };
        let f = sem.symbols.get(*fsym);
        assert_eq!(f.kind, SymbolKind::Field);
        assert_eq!(f.declaration, NodeId::DUMMY);
        assert_eq!(
            f.data_type,
            Some(ResolvedType::Primitive(crate::PrimitiveTy::Integer))
        );
        assert_eq!(
            sem.types.get(fa_id),
            Some(&ResolvedType::Primitive(crate::PrimitiveTy::Integer))
        );
    }

    #[test]
    fn field_access_accumulates_read_and_write_counts() {
        // Regression for #60: a schema-resolved field must accumulate
        // read/write counts on its synthesized symbol, threading the real
        // access mode through `field_resolution` instead of discarding it.
        // `ASSIGN bCust.CustNum = 1` is a write; a bare `bCust.CustNum`
        // expression is a read. Both fold onto the same (tid, field) synthetic.
        let schema = test_schema();
        let write_target = expr_n(ExpressionKind::FieldAccess {
            qualifier: id_expr("bCust"),
            field: id("CustNum"),
        });
        let read_use = expr_n(ExpressionKind::FieldAccess {
            qualifier: id_expr("bCust"),
            field: id("CustNum"),
        });
        let stmts = vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("bCust"),
                target: BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::Assign {
                assignments: push_assigns(&[AssignPair {
                    target: write_target,
                    value: int_lit(1),
                }]),
            }),
            stmt_n(StatementKind::ExpressionStatement(read_use)),
        ];
        let (_t, symbols, _refs, _) = run_full_with_schema(&stmts, &schema);
        let f = symbols
            .iter()
            .find(|(_, s)| s.kind == SymbolKind::Field && s.name == fold_atom("custnum"))
            .expect("synthesized field symbol")
            .1;
        assert_eq!(f.read_count, 1, "one bare field read");
        assert_eq!(f.write_count, 1, "one assignment-target write");
    }

    #[test]
    fn field_access_invalid_field_is_not_in_scope() {
        let schema = test_schema();
        let (stmts, _qual_id, fa_id) = buffer_customer_stmts("BadField");
        let (_t, _s, refs, _) = run_full_with_schema(&stmts, &schema);
        assert_eq!(
            resolution_of(&refs, fa_id),
            &Resolution::Unresolved {
                name: fold_atom("BadField"),
                reason: UnresolvedReason::NotInScope,
            }
        );
    }

    #[test]
    fn field_access_abbreviated_field_resolves_via_schema() {
        // ABL abbreviation: `bCust.CustN` is an unambiguous leading substring
        // of `CustNum`, so it must resolve (no LINT0003) with the schema type.
        let schema = test_schema();
        let (stmts, _qual_id, fa_id) = buffer_customer_stmts("CustN");
        let sem = run_analyze_with_schema(&stmts, &schema);

        let Resolution::Resolved(fsym) = resolution_of(&sem.references, fa_id) else {
            panic!("abbreviated field should resolve");
        };
        let f = sem.symbols.get(*fsym);
        assert_eq!(f.kind, SymbolKind::Field);
        assert_eq!(
            f.data_type,
            Some(ResolvedType::Primitive(crate::PrimitiveTy::Integer))
        );
    }

    #[test]
    fn field_access_buffer_for_unknown_table_is_external() {
        // `DEFINE BUFFER b FOR Ghost` under a loaded schema: the buffer
        // symbol resolves but has no schema link, so its fields keep the
        // legacy `External` resolution (silent) — no new false positives.
        let schema = test_schema();
        let qualifier = id_expr("b");
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier,
            field: id("Anything"),
        });
        let fa_id = expr_nid(fa);
        let stmts = vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("b"),
                target: BufferTarget::Table(id("Ghost")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::ExpressionStatement(fa)),
        ];
        let (_t, _s, refs, _) = run_full_with_schema(&stmts, &schema);
        assert!(matches!(
            resolution_of(&refs, fa_id),
            Resolution::Unresolved {
                reason: UnresolvedReason::External,
                ..
            }
        ));
    }

    #[test]
    fn duplicate_field_access_reuses_one_synthetic_symbol() {
        let schema = test_schema();
        let fa1 = expr_n(ExpressionKind::FieldAccess {
            qualifier: id_expr("bCust"),
            field: id("CustNum"),
        });
        let fa2 = expr_n(ExpressionKind::FieldAccess {
            qualifier: id_expr("bCust"),
            field: id("CustNum"),
        });
        let fa1_id = expr_nid(fa1);
        let fa2_id = expr_nid(fa2);
        let stmts = vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("bCust"),
                target: BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::ExpressionStatement(fa1)),
            stmt_n(StatementKind::ExpressionStatement(fa2)),
        ];
        let (_t, symbols, refs, _) = run_full_with_schema(&stmts, &schema);
        let Resolution::Resolved(f1) = resolution_of(&refs, fa1_id) else {
            panic!("first field access should resolve");
        };
        let Resolution::Resolved(f2) = resolution_of(&refs, fa2_id) else {
            panic!("second field access should resolve");
        };
        // Both references share exactly one synthesized field symbol.
        assert_eq!(f1, f2);
        assert_eq!(
            symbols
                .iter()
                .filter(|(_, s)| s.kind == SymbolKind::Field && s.declaration == NodeId::DUMMY)
                .count(),
            1
        );
    }

    #[test]
    #[cfg(debug_assertions)]
    #[should_panic(expected = "same schema revision")]
    fn stale_table_id_revision_guard() {
        // Declare against a loaded schema (revision ≥ 1), then run resolve
        // against a *different* (empty, revision 0) schema while passing the
        // stale declare revision. `Schema::get_by_id` is a bare `Vec` index,
        // so the tripwire in `resolve_pass` is the only thing standing
        // between a revision mismatch and a silently-wrong resolution.
        let schema_a = test_schema();
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(id_expr("x")))];
        let program = prog(&stmts);
        let (tree, mut symbols, _d, declare_revision) =
            with_ctx("", &schema_a, |ctx_a| declare_pass(program, ctx_a));

        let schema_b = Schema::empty();
        assert_ne!(declare_revision, schema_b.revision());
        with_ctx("", &schema_b, |ctx_b| {
            let _ = resolve_pass(program, ctx_b, &tree, &mut symbols, declare_revision);
        });
    }

    // ---- Read / write counts --------------------------------------------

    #[test]
    fn resolve_assign_counts_reads_and_writes() {
        // ASSIGN x = x + 1.
        let lhs = id_expr("x");
        let rhs_x = id_expr("x");
        let one = int_lit(1);
        let sum = expr_n(ExpressionKind::Add(rhs_x, one));
        let assign = stmt_n(StatementKind::Assign {
            assignments: push_assigns(&[AssignPair {
                target: lhs,
                value: sum,
            }]),
        });
        let stmts = vec![var_stmt_n("x", DataType::Integer), assign];
        let (_t, symbols, _refs, _types) = run_full(&stmts);
        let x = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("x") && s.kind == SymbolKind::Variable)
            .unwrap()
            .0;
        assert_eq!(symbols.get(x).read_count, 1);
        assert_eq!(symbols.get(x).write_count, 1);
    }

    #[test]
    fn resolve_unused_variable_has_zero_counts() {
        let stmts = vec![var_stmt_n("x", DataType::Integer)];
        let (_t, symbols, _refs, _) = run_full(&stmts);
        let x = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("x") && s.kind == SymbolKind::Variable)
            .unwrap()
            .0;
        assert_eq!(symbols.get(x).read_count, 0);
        assert_eq!(symbols.get(x).write_count, 0);
    }

    #[test]
    fn resolve_read_counts_on_display() {
        let use_x = id_expr("x");
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            stmt_n(StatementKind::Display {
                stream_name: None,
                items: vec![oxabl_ast::DisplayItem {
                    expression: use_x,
                    when_condition: None,
                }],
                except: oxabl_ast::ExprList::EMPTY,
                frame: None,
                widget_options: oxabl_ast::ExprList::EMPTY,
            }),
        ];
        let (_t, symbols, _r, _) = run_full(&stmts);
        let x = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("x") && s.kind == SymbolKind::Variable)
            .unwrap()
            .0;
        assert_eq!(symbols.get(x).read_count, 1);
    }

    #[test]
    fn resolve_message_set_counts_as_write() {
        let item = id_expr("greeting");
        let stmts = vec![
            var_stmt_n("greeting", DataType::Character),
            var_stmt_n("answer", DataType::Integer),
            stmt_n(StatementKind::Message {
                items: push_list(&[item]),
                set_targets: vec![id("answer")],
                fields: vec![],
            }),
        ];
        let (_t, symbols, _r, _) = run_full(&stmts);
        let greeting = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("greeting"))
            .unwrap()
            .0;
        let answer = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("answer"))
            .unwrap()
            .0;
        assert_eq!(symbols.get(greeting).read_count, 1);
        assert_eq!(symbols.get(answer).write_count, 1);
        assert_eq!(symbols.get(answer).read_count, 0);
    }

    #[test]
    fn resolve_run_output_argument_counts_as_write() {
        // RUN proc (OUTPUT x).
        let arg_expr = id_expr("x");
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            stmt_n(StatementKind::Run {
                target: RunTarget::literal(push_name("proc")),
                arguments: push_run_args(&[RunArgument {
                    direction: ParameterDirection::Output,
                    expression: arg_expr,
                }]),
                in_handle: None,
                persistent: false,
                persistent_handle: None,
                asynchronous: false,
                async_handle: None,
                event_procedure: None,
                no_error: false,
            }),
        ];
        let (_t, symbols, _r, _) = run_full(&stmts);
        let x = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("x") && s.kind == SymbolKind::Variable)
            .unwrap()
            .0;
        assert_eq!(symbols.get(x).write_count, 1);
        assert_eq!(symbols.get(x).read_count, 0);
    }

    #[test]
    fn resolve_run_input_output_argument_counts_both() {
        let arg_expr = id_expr("x");
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            stmt_n(StatementKind::Run {
                target: RunTarget::literal(push_name("proc")),
                arguments: push_run_args(&[RunArgument {
                    direction: ParameterDirection::InputOutput,
                    expression: arg_expr,
                }]),
                in_handle: None,
                persistent: false,
                persistent_handle: None,
                asynchronous: false,
                async_handle: None,
                event_procedure: None,
                no_error: false,
            }),
        ];
        let (_t, symbols, _r, _) = run_full(&stmts);
        let x = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("x") && s.kind == SymbolKind::Variable)
            .unwrap()
            .0;
        assert_eq!(symbols.get(x).read_count, 1);
        assert_eq!(symbols.get(x).write_count, 1);
    }

    // ---- PASSED_AS_OUTPUT_ARG (LINT0002 write-back exemption) -----------

    /// `RUN proc (<direction> <arg>).` preceded by `DEFINE VARIABLE x`.
    fn run_with_arg(direction: ParameterDirection, arg: ExprId) -> Vec<Statement> {
        vec![
            var_stmt_n("x", DataType::Integer),
            stmt_n(StatementKind::Run {
                target: RunTarget::literal(push_name("proc")),
                arguments: push_run_args(&[RunArgument {
                    direction,
                    expression: arg,
                }]),
                in_handle: None,
                persistent: false,
                persistent_handle: None,
                asynchronous: false,
                async_handle: None,
                event_procedure: None,
                no_error: false,
            }),
        ]
    }

    fn sym_x(symbols: &SymbolTable) -> SymbolId {
        symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("x") && s.kind == SymbolKind::Variable)
            .unwrap()
            .0
    }

    #[test]
    fn resolve_run_output_argument_sets_passed_as_output_arg() {
        let stmts = run_with_arg(ParameterDirection::Output, id_expr("x"));
        let (_t, symbols, _r, _) = run_full(&stmts);
        let x = symbols.get(sym_x(&symbols));
        assert!(x.flags.contains(SymbolFlags::PASSED_AS_OUTPUT_ARG));
        assert_eq!(x.read_count, 0);
        assert_eq!(x.write_count, 1);
    }

    #[test]
    fn resolve_run_input_output_argument_sets_passed_as_output_arg() {
        let stmts = run_with_arg(ParameterDirection::InputOutput, id_expr("x"));
        let (_t, symbols, _r, _) = run_full(&stmts);
        let x = symbols.get(sym_x(&symbols));
        assert!(x.flags.contains(SymbolFlags::PASSED_AS_OUTPUT_ARG));
        assert_eq!(x.read_count, 1);
        assert_eq!(x.write_count, 1);
    }

    #[test]
    fn resolve_run_return_argument_sets_passed_as_output_arg() {
        let stmts = run_with_arg(ParameterDirection::Return, id_expr("x"));
        let (_t, symbols, _r, _) = run_full(&stmts);
        let x = symbols.get(sym_x(&symbols));
        assert!(x.flags.contains(SymbolFlags::PASSED_AS_OUTPUT_ARG));
        assert_eq!(x.read_count, 1);
        assert_eq!(x.write_count, 1);
    }

    #[test]
    fn resolve_run_input_argument_does_not_set_passed_as_output_arg() {
        // INPUT is an ordinary read; the flag means "a callee writes here".
        let stmts = run_with_arg(ParameterDirection::Input, id_expr("x"));
        let (_t, symbols, _r, _) = run_full(&stmts);
        let x = symbols.get(sym_x(&symbols));
        assert!(!x.flags.contains(SymbolFlags::PASSED_AS_OUTPUT_ARG));
        assert_eq!(x.read_count, 1);
    }

    #[test]
    fn resolve_local_assignment_does_not_set_passed_as_output_arg() {
        // Underpins LINT0002's R3: `x = 1` bumps write_count but must not
        // look like a callee write-back.
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            stmt_n(StatementKind::Assignment {
                target: id_expr("x"),
                value: int_lit(1),
            }),
        ];
        let (_t, symbols, _r, _) = run_full(&stmts);
        let x = symbols.get(sym_x(&symbols));
        assert!(!x.flags.contains(SymbolFlags::PASSED_AS_OUTPUT_ARG));
        assert_eq!(x.write_count, 1);
    }

    #[test]
    fn resolve_non_identifier_output_argument_is_a_no_op() {
        // A non-identifier write-back target (member/field lvalue) and an
        // unresolved name both miss the reference lookup: no panic, and no
        // flag lands on an unrelated symbol.
        let field = expr_n(ExpressionKind::FieldAccess {
            qualifier: id_expr("no-such-table"),
            field: id("fld"),
        });
        for arg in [field, id_expr("no-such-var")] {
            let stmts = run_with_arg(ParameterDirection::Output, arg);
            let (_t, symbols, _r, _) = run_full(&stmts);
            for (_, s) in symbols.iter() {
                assert!(
                    !s.flags.contains(SymbolFlags::PASSED_AS_OUTPUT_ARG),
                    "unexpected flag on {:?}",
                    s.name
                );
            }
        }
    }

    // ---- Unmodelled-statement crediting (#128) ---------------------------

    /// Build a `Skipped` node harvesting the given names, as the parser would
    /// for e.g. `PUT v-total.`.
    fn skipped_stmt_n(names: &[&str]) -> Statement {
        stmt_n(StatementKind::Skipped {
            names: names.iter().copied().map(id).collect(),
            may_reference_tables: false,
            lead: Default::default(),
        })
    }

    fn touched(symbols: &SymbolTable, sid: SymbolId) -> bool {
        symbols
            .get(sid)
            .flags
            .contains(SymbolFlags::TOUCHED_BY_UNMODELLED_STATEMENT)
    }

    #[test]
    fn unmodelled_statement_flags_the_variable_it_names() {
        let stmts = vec![var_stmt_n("x", DataType::Integer), skipped_stmt_n(&["x"])];
        let (_t, symbols, _r, _ty) = run_full(&stmts);
        assert!(touched(&symbols, sym_x(&symbols)));
    }

    /// R4: the flag is the *only* signal this adds. Inflating the counts would
    /// suppress every rule for free, but it would make a shared signal lie about
    /// what the code does — and #126's def-use work reads that signal.
    #[test]
    fn unmodelled_statement_leaves_the_counts_exact() {
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            skipped_stmt_n(&["x", "x", "x"]),
        ];
        let (_t, symbols, _r, _ty) = run_full(&stmts);
        let x = symbols.get(sym_x(&symbols));
        assert_eq!(x.read_count, 0);
        assert_eq!(x.write_count, 0);
    }

    /// R3 / R8, and the property the whole design rests on: the harvest resolves
    /// through `lookup_statement_ident`, which cannot write `references`. If it
    /// ever routed through `resolve_expr_ident` instead, every garbage name in a
    /// skipped statement would land in the table as `Unresolved` and LINT0001
    /// would report it.
    #[test]
    fn unresolvable_harvested_names_touch_neither_references_nor_diagnostics() {
        let baseline = vec![var_stmt_n("x", DataType::Integer)];
        let with_skip = vec![
            var_stmt_n("x", DataType::Integer),
            skipped_stmt_n(&["no-such-name", "another-ghost"]),
        ];

        let schema = Schema::empty();
        let baseline_program = prog(&baseline);
        let with_skip_program = prog(&with_skip);
        with_ctx("", &schema, |ctx| {
            let (tree_a, mut sym_a, _d, rev_a) = declare_pass(baseline_program, ctx);
            let (refs_a, _t, diags_a, _l) =
                resolve_pass(baseline_program, ctx, &tree_a, &mut sym_a, rev_a);
            let (tree_b, mut sym_b, _d, rev_b) = declare_pass(with_skip_program, ctx);
            let (refs_b, _t, diags_b, _l) =
                resolve_pass(with_skip_program, ctx, &tree_b, &mut sym_b, rev_b);

            assert_eq!(refs_a.iter().count(), refs_b.iter().count());
            assert_eq!(refs_b.iter().count(), 0);
            assert!(diags_a.is_empty());
            assert!(diags_b.is_empty(), "unexpected diagnostics: {diags_b:?}");
        });
    }

    /// KTD8: only `NamespaceId::Values` is credited. A flag on a buffer or table
    /// could never suppress anything — the three rules restrict themselves to
    /// `Variable` and `Parameter` — and each extra namespace would cost a full
    /// scope-chain walk per harvested miss.
    #[test]
    fn unmodelled_statement_credits_only_the_values_namespace() {
        let stmts = vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("b-cust"),
                target: BufferTarget::Table(id("customer")),
                preselect: false,
                label: None,
                xml_options: Default::default(),
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            skipped_stmt_n(&["b-cust"]),
        ];
        let (_t, symbols, _r, _ty) = run_full(&stmts);
        for (_, s) in symbols.iter() {
            assert!(
                !s.flags
                    .contains(SymbolFlags::TOUCHED_BY_UNMODELLED_STATEMENT),
                "buffer symbol {:?} should not be credited",
                s.name
            );
        }
    }

    #[test]
    fn unmodelled_statement_with_no_names_flags_nothing() {
        let stmts = vec![var_stmt_n("x", DataType::Integer), skipped_stmt_n(&[])];
        let (_t, symbols, _r, _ty) = run_full(&stmts);
        for (_, s) in symbols.iter() {
            assert!(
                !s.flags
                    .contains(SymbolFlags::TOUCHED_BY_UNMODELLED_STATEMENT)
            );
        }
    }

    /// The accumulate-then-flush-once contract (the Salsa-ready invariant): a
    /// second run over the same AST must produce identical flags and counts.
    #[test]
    fn unmodelled_touch_flush_is_idempotent() {
        let stmts = vec![var_stmt_n("x", DataType::Integer), skipped_stmt_n(&["x"])];
        let schema = Schema::empty();
        let program = prog(&stmts);
        with_ctx("", &schema, |ctx| {
            let (tree, mut symbols, _d, rev) = declare_pass(program, ctx);
            let _ = resolve_pass(program, ctx, &tree, &mut symbols, rev);
            let first: Vec<_> = symbols
                .iter()
                .map(|(_, s)| (s.flags, s.read_count, s.write_count))
                .collect();
            let _ = resolve_pass(program, ctx, &tree, &mut symbols, rev);
            let second: Vec<_> = symbols
                .iter()
                .map(|(_, s)| (s.flags, s.read_count, s.write_count))
                .collect();
            assert_eq!(first, second);
        });
    }

    // ---- Idempotence ----------------------------------------------------

    #[test]
    fn resolve_pass_is_idempotent_for_counts() {
        let use_x = id_expr("x");
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            stmt_n(StatementKind::ExpressionStatement(use_x)),
        ];
        let schema = Schema::empty();
        let program = prog(&stmts);
        with_ctx("", &schema, |ctx| {
            let (tree, mut symbols, _d, rev) = declare_pass(program, ctx);
            let _ = resolve_pass(program, ctx, &tree, &mut symbols, rev);
            let _ = resolve_pass(program, ctx, &tree, &mut symbols, rev);
            let x = symbols
                .iter()
                .find(|(_, s)| s.name == fold_atom("x") && s.kind == SymbolKind::Variable)
                .unwrap()
                .0;
            // Running twice yields 1, not 2 — Salsa-ready precondition.
            assert_eq!(symbols.get(x).read_count, 1);
        });
    }

    // ---- Statement-level buffer references ------------------------------

    #[test]
    fn resolve_delete_buffer_bumps_read_count() {
        let stmts = vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("bCust"),
                target: BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::Delete {
                buffer: id("bCust"),
                no_error: false,
            }),
        ];
        let (_t, symbols, _r, _) = run_full(&stmts);
        let b = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("bcust"))
            .unwrap()
            .0;
        assert_eq!(symbols.get(b).read_count, 1);
    }

    #[test]
    fn resolve_for_each_implicit_buffer_counts() {
        let stmts = vec![stmt_n(StatementKind::ForEach {
            buffer: id("Customer"),
            of_relation: None,
            where_clause: None,
            lock_type: LockType::NoLock,
            on_actions: ExprList::EMPTY,
            joins: Default::default(),
            body: list(vec![]),
        })];
        let (_t, symbols, _r, _) = run_full(&stmts);
        let b = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("customer") && s.kind == SymbolKind::Buffer)
            .unwrap()
            .0;
        // The FOR-EACH buffer name is itself the only resolving read.
        assert_eq!(symbols.get(b).read_count, 1);
    }

    // ---- Binary / unary expression recursion ----------------------------

    #[test]
    fn resolve_arithmetic_expression_walks_both_sides() {
        let lhs = id_expr("a");
        let rhs = id_expr("b");
        let sum = expr_n(ExpressionKind::Add(lhs, rhs));
        let stmts = vec![
            var_stmt_n("a", DataType::Integer),
            var_stmt_n("b", DataType::Integer),
            stmt_n(StatementKind::ExpressionStatement(sum)),
        ];
        let (_t, symbols, _r, _) = run_full(&stmts);
        for name in ["a", "b"] {
            let s = symbols
                .iter()
                .find(|(_, s)| s.name == fold_atom(name))
                .unwrap()
                .0;
            assert_eq!(symbols.get(s).read_count, 1);
        }
    }

    #[test]
    fn resolve_logical_and_walks_both_sides() {
        let lhs = id_expr("p");
        let rhs = id_expr("q");
        let and_expr = expr_n(ExpressionKind::And(lhs, rhs));
        let stmts = vec![
            var_stmt_n("p", DataType::Logical),
            var_stmt_n("q", DataType::Logical),
            stmt_n(StatementKind::ExpressionStatement(and_expr)),
        ];
        let (_t, symbols, _r, _) = run_full(&stmts);
        for name in ["p", "q"] {
            let s = symbols
                .iter()
                .find(|(_, s)| s.name == fold_atom(name))
                .unwrap()
                .0;
            assert_eq!(symbols.get(s).read_count, 1);
        }
    }

    #[test]
    fn resolve_negate_walks_operand() {
        let x = id_expr("x");
        let x_id = expr_nid(x);
        let neg = expr_n(ExpressionKind::Negate(x));
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            stmt_n(StatementKind::ExpressionStatement(neg)),
        ];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, x_id),
            Resolution::Resolved(_)
        ));
    }

    #[test]
    fn resolve_array_access_walks_array_and_index() {
        let arr = id_expr("arr");
        let arr_id = expr_nid(arr);
        let idx = id_expr("i");
        let idx_id = expr_nid(idx);
        let ax = expr_n(ExpressionKind::ArrayAccess {
            array: arr,
            index: idx,
        });
        let stmts = vec![
            var_stmt_extent("arr", DataType::Integer, 5),
            var_stmt_n("i", DataType::Integer),
            stmt_n(StatementKind::ExpressionStatement(ax)),
        ];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, arr_id),
            Resolution::Resolved(_)
        ));
        assert!(matches!(
            resolution_of(&refs, idx_id),
            Resolution::Resolved(_)
        ));
    }

    // ---- Namespace shadowing --------------------------------------------

    #[test]
    fn resolve_bare_identifier_prefers_variable_over_buffer() {
        // Variable `customer` and buffer `customer` both declared at root.
        // A bare identifier `customer` in a value position resolves to the
        // variable (Values NS wins over Buffers for bare idents).
        let use_customer = id_expr("customer");
        let use_id = expr_nid(use_customer);
        let stmts = vec![
            var_stmt_n("customer", DataType::Integer),
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("customer"),
                target: BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::ExpressionStatement(use_customer)),
        ];
        let (_t, symbols, refs, _) = run_full(&stmts);
        let Resolution::Resolved(sym) = resolution_of(&refs, use_id) else {
            panic!("expected resolved");
        };
        assert_eq!(symbols.get(*sym).kind, SymbolKind::Variable);
    }

    #[test]
    fn resolve_field_qualifier_finds_buffer_not_variable() {
        // Same name variable + buffer — `customer.field` must resolve the
        // qualifier via Buffers namespace.
        let qualifier = id_expr("customer");
        let qual_id = expr_nid(qualifier);
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier,
            field: id("CustNum"),
        });
        let stmts = vec![
            var_stmt_n("customer", DataType::Integer),
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("customer"),
                target: BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::ExpressionStatement(fa)),
        ];
        let (_t, symbols, refs, _) = run_full_with_schema_loaded(&stmts, true);
        let Resolution::Resolved(sym) = resolution_of(&refs, qual_id) else {
            panic!("expected resolved");
        };
        assert_eq!(symbols.get(*sym).kind, SymbolKind::Buffer);
    }

    // ---- Method / member external --------------------------------------

    #[test]
    fn resolve_method_call_recurses_into_object() {
        let obj = id_expr("svc");
        let obj_id = expr_nid(obj);
        let mc = expr_n(ExpressionKind::MethodCall {
            object: obj,
            method: id("doIt"),
            arguments: push_list(&[]),
        });
        let stmts = vec![
            var_stmt_n("svc", DataType::Class("Foo".into())),
            stmt_n(StatementKind::ExpressionStatement(mc)),
        ];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, obj_id),
            Resolution::Resolved(_)
        ));
    }

    #[test]
    fn resolve_member_access_recurses_into_object() {
        let obj = id_expr("thing");
        let obj_id = expr_nid(obj);
        let ma = expr_n(ExpressionKind::MemberAccess {
            object: obj,
            member: id("X"),
        });
        let stmts = vec![
            var_stmt_n("thing", DataType::Handle),
            stmt_n(StatementKind::ExpressionStatement(ma)),
        ];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, obj_id),
            Resolution::Resolved(_)
        ));
    }

    // ---- Types side table -----------------------------------------------

    #[test]
    fn resolve_types_side_table_contains_variable_decl() {
        let vdecl = var_stmt_n("x", DataType::Integer);
        let vid = vdecl.id;
        let stmts = vec![vdecl];
        let (_t, _s, _r, types) = run_full(&stmts);
        assert_eq!(
            types.get(vid),
            Some(&ResolvedType::Primitive(crate::PrimitiveTy::Integer))
        );
    }

    #[test]
    fn resolve_types_side_table_contains_function_return_type() {
        let fdecl = stmt_n(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("sum"),
            return_type: DataType::Decimal,
            body: list(vec![]),
        });
        let fid = fdecl.id;
        let stmts = vec![fdecl];
        let (_t, _s, _r, types) = run_full(&stmts);
        assert_eq!(
            types.get(fid),
            Some(&ResolvedType::Primitive(crate::PrimitiveTy::Decimal))
        );
    }

    #[test]
    fn resolve_types_side_table_contains_property_type() {
        let pdecl = stmt_n(StatementKind::Property(Box::new(PropertyDef {
            extent: None,
            access: AccessModifier::Public,
            is_static: false,
            is_abstract: false,
            name: id("Name"),
            data_type: DataType::Character,
            no_undo: false,
            get_body: Some(StmtList::EMPTY),
            set_body: Some(StmtList::EMPTY),
            get_parameters: list(vec![]),
            set_parameters: list(vec![]),
            get_span: None,
            set_span: None,
        })));
        let pid = pdecl.id;
        let stmts = vec![stmt_n(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("Foo"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![pdecl]),
        })];
        let (_t, _s, _r, types) = run_full(&stmts);
        assert_eq!(
            types.get(pid),
            Some(&ResolvedType::Primitive(crate::PrimitiveTy::Character))
        );
    }

    #[test]
    fn resolve_variable_initializer_counts_rhs_read() {
        // DEFINE VARIABLE y AS INTEGER INITIAL x.
        let init_use = id_expr("x");
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            var_stmt_with_init("y", DataType::Integer, init_use),
        ];
        let (_t, symbols, _r, _) = run_full(&stmts);
        let x = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("x") && s.kind == SymbolKind::Variable)
            .unwrap()
            .0;
        assert_eq!(symbols.get(x).read_count, 1);
    }

    // ---- Class type upgrade ---------------------------------------------

    #[test]
    fn resolve_class_typed_variable_upgrades_to_class() {
        let stmts = vec![
            stmt_n(StatementKind::Class {
                type_parameters: None,
                supertype_arguments: None,
                name: id("Foo"),
                inherits: None,
                implements: vec![],
                is_abstract: false,
                is_final: false,
                use_widget_pool: false,
                body: list(vec![]),
            }),
            var_stmt_n("svc", DataType::Class("Foo".into())),
        ];
        let (_t, symbols, _r, _) = run_full(&stmts);
        let foo_sym = symbols
            .iter()
            .find(|(_, s)| s.kind == SymbolKind::Class && s.name == fold_atom("foo"))
            .unwrap()
            .0;
        let svc = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("svc") && s.kind == SymbolKind::Variable)
            .unwrap()
            .0;
        assert_eq!(
            symbols.get(svc).data_type,
            Some(ResolvedType::Class(foo_sym))
        );
    }

    #[test]
    fn resolve_class_typed_variable_unknown_class_stays_unknown() {
        let stmts = vec![var_stmt_n("svc", DataType::Class("Bar".into()))];
        let (_t, symbols, _r, _) = run_full(&stmts);
        let svc = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("svc") && s.kind == SymbolKind::Variable)
            .unwrap()
            .0;
        // No Bar in Types namespace → stays Unknown.
        assert_eq!(symbols.get(svc).data_type, Some(ResolvedType::Unknown));
    }

    // ---- Control-flow walking -------------------------------------------

    #[test]
    fn resolve_if_condition_and_branches_walked() {
        let cond = id_expr("flag");
        let cond_id = expr_nid(cond);
        let then_use = id_expr("a");
        let then_id = expr_nid(then_use);
        let if_stmt = stmt_n(StatementKind::If {
            condition: cond,
            then_branch: sid(stmt_n(StatementKind::ExpressionStatement(then_use))),
            else_branch: None,
        });
        let stmts = vec![
            var_stmt_n("flag", DataType::Logical),
            var_stmt_n("a", DataType::Integer),
            if_stmt,
        ];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, cond_id),
            Resolution::Resolved(_)
        ));
        assert!(matches!(
            resolution_of(&refs, then_id),
            Resolution::Resolved(_)
        ));
    }

    #[test]
    fn resolve_case_expression_and_when_values_walked() {
        let discr = id_expr("x");
        let discr_id = expr_nid(discr);
        let matcher = int_lit(1);
        let body_use = id_expr("y");
        let body_id = expr_nid(body_use);
        let case = stmt_n(StatementKind::Case {
            expression: discr,
            when_branches: vec![oxabl_ast::WhenBranch {
                values: push_list(&[matcher]),
                body: list(vec![stmt_n(StatementKind::ExpressionStatement(body_use))]),
            }],
            otherwise: None,
        });
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            var_stmt_n("y", DataType::Integer),
            case,
        ];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, discr_id),
            Resolution::Resolved(_)
        ));
        assert!(matches!(
            resolution_of(&refs, body_id),
            Resolution::Resolved(_)
        ));
    }

    #[test]
    fn resolve_preproc_if_walks_both_branches() {
        let then_use = id_expr("x");
        let then_id = expr_nid(then_use);
        let else_use = id_expr("y");
        let else_id = expr_nid(else_use);
        let cond = expr_n(ExpressionKind::Literal(Literal::Boolean(BooleanLiteral {
            span: Span { start: 0, end: 4 },
            value: true,
        })));
        let pif = stmt_n(StatementKind::PreprocIf(PreprocIf {
            condition: cond,
            then_branch: list(vec![stmt_n(StatementKind::ExpressionStatement(then_use))]),
            elseif_branches: vec![],
            else_branch: Some(list(vec![stmt_n(StatementKind::ExpressionStatement(
                else_use,
            ))])),
        }));
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            var_stmt_n("y", DataType::Integer),
            pif,
        ];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, then_id),
            Resolution::Resolved(_)
        ));
        assert!(matches!(
            resolution_of(&refs, else_id),
            Resolution::Resolved(_)
        ));
    }

    // ---- Procedure / function body scope chain --------------------------

    #[test]
    fn resolve_inside_procedure_sees_file_scope_variable() {
        let body_use = id_expr("outer");
        let use_id = expr_nid(body_use);
        let proc = stmt_n(StatementKind::Procedure {
            name: id("p"),
            body: list(vec![stmt_n(StatementKind::ExpressionStatement(body_use))]),
            is_prototype: false,
            is_external: false,
        });
        let stmts = vec![var_stmt_n("outer", DataType::Integer), proc];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, use_id),
            Resolution::Resolved(_)
        ));
    }

    #[test]
    fn resolve_inside_method_sees_method_parameter() {
        let body_use = id_expr("arg");
        let use_id = expr_nid(body_use);
        let method = stmt_n(StatementKind::Method {
            extent: None,
            access: AccessModifier::Public,
            is_static: false,
            is_abstract: false,
            is_override: false,
            is_final: false,
            return_type: None,
            name: id("m"),
            parameters: list(vec![param_stmt(
                "arg",
                ParameterDirection::Input,
                DataType::Integer,
            )]),
            body: list(vec![stmt_n(StatementKind::ExpressionStatement(body_use))]),
        });
        let stmts = vec![stmt_n(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("C"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: list(vec![method]),
        })];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, use_id),
            Resolution::Resolved(_)
        ));
    }

    // ---- Literal / preproc reference — no entry ------------------------

    #[test]
    fn resolve_literal_has_no_reference_entry() {
        let lit = int_lit(42);
        let lit_id = expr_nid(lit);
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(lit))];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(refs.get(lit_id).is_none());
    }

    #[test]
    fn resolve_preproc_reference_has_no_entry() {
        let pref = expr_n(ExpressionKind::PreprocReference(push_name("foo")));
        let pref_id = expr_nid(pref);
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(pref))];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(refs.get(pref_id).is_none());
    }

    // ---- CREATE buffer / handle ----------------------------------------

    #[test]
    fn resolve_create_buffer_bumps_write() {
        let stmts = vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("bCust"),
                target: BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::Create {
                target: CreateTarget::Name(id("bCust")),
                no_error: false,
            }),
        ];
        let (_t, symbols, _r, _) = run_full(&stmts);
        let b = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("bcust"))
            .unwrap()
            .0;
        assert_eq!(symbols.get(b).write_count, 1);
    }

    // ---- ON trigger block walks -----------------------------------------

    #[test]
    fn resolve_on_trigger_block_walks_body() {
        let body_use = id_expr("x");
        let use_id = expr_nid(body_use);
        let on = stmt_n(StatementKind::On {
            kind: OnKind::UiEvent {
                clauses: vec![oxabl_ast::OnEventClause {
                    events: vec![id("CHOOSE")],
                    widgets: vec![],
                }],
                anywhere: false,
                action: OnAction::Block(sid(stmt_n(StatementKind::Block(list(vec![stmt_n(
                    StatementKind::ExpressionStatement(body_use),
                )]))))),
            },
        });
        let stmts = vec![var_stmt_n("x", DataType::Integer), on];
        let (_t, _s, refs, _) = run_full(&stmts);
        assert!(matches!(
            resolution_of(&refs, use_id),
            Resolution::Resolved(_)
        ));
    }

    // ---- Builtins visible inside nested scope ---------------------------

    #[test]
    fn resolve_builtin_visible_inside_procedure() {
        let use_s = id_expr("SESSION");
        let use_id = expr_nid(use_s);
        let proc = stmt_n(StatementKind::Procedure {
            name: id("p"),
            body: list(vec![stmt_n(StatementKind::ExpressionStatement(use_s))]),
            is_prototype: false,
            is_external: false,
        });
        let stmts = vec![proc];
        let (_t, symbols, refs, _) = run_full(&stmts);
        let Resolution::Resolved(sym) = resolution_of(&refs, use_id) else {
            panic!("expected resolved");
        };
        assert_eq!(symbols.get(*sym).kind, SymbolKind::BuiltIn);
    }

    // ---- Table reads in buffer, empty-table, and query forms (#130) ------
    //
    // These forms name a table without reading a field of it, so nothing in the
    // expression walk ever sees them. Until #130 they left the backing symbol at
    // `read_count == 0`, which made LINT0002's table-parameter redirect report a
    // `TABLE FOR tt` parameter whose temp-table was used only this way.

    /// A marked `Skipped` node, as the parser builds for `DEFINE QUERY`,
    /// `OPEN QUERY`, and `EMPTY TEMP-TABLE`.
    fn skipped_table_stmt_n(names: &[&str]) -> Statement {
        stmt_n(StatementKind::Skipped {
            names: names.iter().copied().map(id).collect(),
            may_reference_tables: true,
            lead: Default::default(),
        })
    }

    fn tt_stmt_n(name: &str) -> Statement {
        stmt_n(StatementKind::DefineTempTable(Box::new(TempTableDef {
            access: None,
            is_static: false,
            name: id(name),
            no_undo: false,
            like_table: None,
            validate: false,
            use_indexes: vec![],
            indexes: vec![],
            xml_options: None,
            fields: vec![],
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })))
    }

    fn buffer_stmt_n(name: &str, target: BufferTarget) -> Statement {
        stmt_n(StatementKind::DefineBuffer {
            access: None,
            is_static: false,
            name: id(name),
            target,
            preselect: false,
            label: None,
            xml_options: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })
    }

    /// Reads recorded on the `Buffers`-namespace symbol called `name` — the
    /// namespace both temp-tables and buffers declare into.
    #[track_caller]
    fn buffer_reads(tree: &ScopeTree, symbols: &SymbolTable, name: &str) -> u32 {
        find_symbol(tree, symbols, NamespaceId::Buffers, name)
            .unwrap_or_else(|| panic!("no Buffers symbol named {name}"))
            .read_count
    }

    /// R1 + R2: both `BufferTarget` spellings credit the temp-table they name.
    /// The buffer being *declared* is not itself read by its own definition, so
    /// it stays at zero — crediting it would resurrect the false positive one
    /// level up.
    #[test]
    fn define_buffer_credits_its_target_in_both_spellings() {
        for target in [
            BufferTarget::Table(id("ttItem")),
            BufferTarget::TempTable(id("ttItem")),
        ] {
            let stmts = vec![tt_stmt_n("ttItem"), buffer_stmt_n("bItem", target)];
            let (tree, symbols, _r, _ty) = run_full(&stmts);
            assert_eq!(buffer_reads(&tree, &symbols, "ttItem"), 1);
            assert_eq!(buffer_reads(&tree, &symbols, "bItem"), 0);
        }
    }

    #[test]
    fn two_buffer_definitions_credit_two_reads() {
        let stmts = vec![
            tt_stmt_n("ttItem"),
            buffer_stmt_n("bItem", BufferTarget::Table(id("ttItem"))),
            buffer_stmt_n("bItem2", BufferTarget::TempTable(id("ttItem"))),
        ];
        let (tree, symbols, _r, _ty) = run_full(&stmts);
        assert_eq!(buffer_reads(&tree, &symbols, "ttItem"), 2);
    }

    /// R3: `DEFINE PARAMETER BUFFER b FOR tt.` has the same defect and the same
    /// fix. No issue owns it but this one — it never routes through a skip
    /// helper, so #128's carrier could never have reached it.
    #[test]
    fn define_parameter_buffer_credits_its_target() {
        let stmts = vec![
            tt_stmt_n("ttItem"),
            stmt_n(StatementKind::DefineParameter {
                direction: ParameterDirection::Input,
                param_type: ParameterType::Buffer {
                    name: id("bItem"),
                    target: id("ttItem"),
                },
            }),
        ];
        let (tree, symbols, _r, _ty) = run_full(&stmts);
        assert_eq!(buffer_reads(&tree, &symbols, "ttItem"), 1);
    }

    /// The inline-signature buffer parameter whose name equals its target keeps
    /// the same self-credit guard as `DEFINE BUFFER`.
    #[test]
    fn same_name_buffer_parameter_does_not_self_credit() {
        let stmts = vec![stmt_n(StatementKind::DefineParameter {
            direction: ParameterDirection::Input,
            param_type: ParameterType::Buffer {
                name: id("Customer"),
                target: id("Customer"),
            },
        })];
        let (tree, symbols, _r, _ty) = run_full(&stmts);
        assert_eq!(buffer_reads(&tree, &symbols, "Customer"), 0);
    }

    #[test]
    fn declare_buffer_parameter_links_schema_table_id() {
        let schema = test_schema();
        let stmts = vec![stmt_n(StatementKind::DefineParameter {
            direction: ParameterDirection::Input,
            param_type: ParameterType::Buffer {
                name: id("bCust"),
                target: id("Customer"),
            },
        })];
        let program = prog(&stmts);
        with_ctx("", &schema, |ctx| {
            let (tree, symbols, _d, _rev) = declare_pass(program, ctx);
            let bsym = tree
                .resolve_name(ScopeId::ROOT, NamespaceId::Buffers, "bcust")
                .expect("buffer declared");
            assert_eq!(
                symbols.get(bsym).table_id,
                schema.table_id(&fold_atom("customer"))
            );
        });
    }

    /// Other parameter shapes are untouched: a scalar parameter names no table,
    /// and must not acquire a read on anything.
    #[test]
    fn scalar_parameter_credits_no_table() {
        let stmts = vec![
            tt_stmt_n("ttItem"),
            stmt_n(StatementKind::DefineParameter {
                direction: ParameterDirection::Input,
                param_type: ParameterType::Variable {
                    name: id("ttItem"),
                    type_source: TypeSource::Explicit(DataType::Integer),
                    no_undo: false,
                    extent: None,
                },
            }),
        ];
        let (tree, symbols, _r, _ty) = run_full(&stmts);
        assert_eq!(buffer_reads(&tree, &symbols, "ttItem"), 0);
    }

    /// KTD6's guard. `DEFINE BUFFER Customer FOR Customer.` is the standard ABL
    /// block-scoping idiom, and the declare pass has already bound the new buffer
    /// under that same folded name — so an unguarded lookup resolves the target
    /// to the buffer being declared and self-credits it. A buffer that reads
    /// itself into existence would silence every count-gated rule for free.
    #[test]
    fn same_name_buffer_idiom_does_not_self_credit() {
        let stmts = vec![buffer_stmt_n(
            "Customer",
            BufferTarget::Table(id("Customer")),
        )];
        let (tree, symbols, _r, _ty) = run_full(&stmts);
        assert_eq!(buffer_reads(&tree, &symbols, "Customer"), 0);
    }

    /// R10: an unresolvable target is silent — no diagnostic, no `references`
    /// entry. A raw `{&macro}` target that survived to the AST is the same case:
    /// it names nothing resolvable and must not be reported.
    #[test]
    fn unknown_and_preprocessor_buffer_targets_stay_silent() {
        let stmts = vec![
            buffer_stmt_n("bGhost", BufferTarget::Table(id("no-such-table"))),
            buffer_stmt_n("bMacro", BufferTarget::TempTable(id("{&tt-name}"))),
        ];
        let schema = Schema::empty();
        let program = prog(&stmts);
        with_ctx("", &schema, |ctx| {
            let (tree, mut symbols, _d, rev) = declare_pass(program, ctx);
            let (refs, _t, diags, _l) = resolve_pass(program, ctx, &tree, &mut symbols, rev);
            assert_eq!(refs.iter().count(), 0);
            assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
        });
    }

    /// R5: the marker is what earns the harvest a table-namespace lookup.
    #[test]
    fn marked_skipped_names_credit_an_in_scope_temp_table() {
        let stmts = vec![tt_stmt_n("ttItem"), skipped_table_stmt_n(&["q", "ttItem"])];
        let (tree, symbols, _r, _ty) = run_full(&stmts);
        assert_eq!(buffer_reads(&tree, &symbols, "ttItem"), 1);
    }

    /// R6: and an unmarked one does not. This is the whole reason the marker
    /// exists rather than crediting every skipped statement's harvest — an
    /// ordinary `PUT` naming a token that happens to match a temp-table must not
    /// silence the rules for that table.
    #[test]
    fn unmarked_skipped_names_credit_no_table() {
        let stmts = vec![tt_stmt_n("ttItem"), skipped_stmt_n(&["ttItem"])];
        let (tree, symbols, _r, _ty) = run_full(&stmts);
        assert_eq!(buffer_reads(&tree, &symbols, "ttItem"), 0);
    }

    /// R7: the two lookups are independent, not alternatives. A marked node
    /// still gives an in-scope scalar #128's uncertainty flag, and still leaves
    /// its counts exact — the parser cannot tell a read from a write inside a
    /// grammar it does not model, and that was never the table side's claim.
    #[test]
    fn marked_skipped_still_flags_values_and_leaves_their_counts_exact() {
        let stmts = vec![
            var_stmt_n("x", DataType::Integer),
            skipped_table_stmt_n(&["x"]),
        ];
        let (_t, symbols, _r, _ty) = run_full(&stmts);
        let x = symbols.get(sym_x(&symbols));
        assert!(
            x.flags
                .contains(SymbolFlags::TOUCHED_BY_UNMODELLED_STATEMENT)
        );
        assert_eq!(x.read_count, 0);
        assert_eq!(x.write_count, 0);
    }

    /// R10 for the skipped half: the harvest is deliberately over-inclusive, so
    /// a candidate that resolves nowhere must produce nothing at all. Routing it
    /// through anything that records `Unresolved` would turn every stray token in
    /// a query into a LINT0001 report.
    #[test]
    fn unknown_marked_candidates_create_no_reference_and_no_diagnostic() {
        let stmts = vec![
            tt_stmt_n("ttItem"),
            skipped_table_stmt_n(&["no-such-name", "another-ghost"]),
        ];
        let schema = Schema::empty();
        let program = prog(&stmts);
        with_ctx("", &schema, |ctx| {
            let (tree, mut symbols, _d, rev) = declare_pass(program, ctx);
            let (refs, _t, diags, _l) = resolve_pass(program, ctx, &tree, &mut symbols, rev);
            assert_eq!(refs.iter().count(), 0);
            assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
        });
    }

    /// KTD5's shadowing case, stated as a test because it looks like a bug
    /// otherwise: one token can resolve in both namespaces, and both sides fire.
    /// That ambiguity is precisely why the statement is still marked skipped —
    /// the value side records "we cannot judge this", the table side supplies the
    /// count the redirect needs, and neither can be inferred from the other.
    #[test]
    fn a_marked_candidate_may_credit_both_namespaces_under_shadowing() {
        let stmts = vec![
            tt_stmt_n("item"),
            var_stmt_n("item", DataType::Integer),
            skipped_table_stmt_n(&["item"]),
        ];
        let (tree, symbols, _r, _ty) = run_full(&stmts);
        assert_eq!(buffer_reads(&tree, &symbols, "item"), 1);
        let v = symbols
            .iter()
            .find(|(_, s)| s.name == fold_atom("item") && s.kind == SymbolKind::Variable)
            .expect("variable `item`")
            .1;
        assert!(
            v.flags
                .contains(SymbolFlags::TOUCHED_BY_UNMODELLED_STATEMENT)
        );
        assert_eq!(v.read_count, 0);
    }

    /// KTD8: a bare schema table is still credited by nobody. `FIND` and `FOR
    /// EACH` behave the same way today — `synth_table_buffer_symbol` inserts into
    /// the `SymbolTable` without binding into the `ScopeTree`, and nothing
    /// declares into `NamespaceId::Tables` at all. Fixing that is a semantic-model
    /// change with visible `oxabl analyze` consequences, deliberately out of
    /// scope here. This test pins the boundary so the follow-up has a starting
    /// point rather than a surprise.
    #[test]
    fn schema_only_targets_retain_current_no_credit_behavior() {
        let stmts = vec![buffer_stmt_n("bCust", BufferTarget::Table(id("Customer")))];
        let (tree, symbols, _r, _ty) = run_full(&stmts);
        assert!(find_symbol(&tree, &symbols, NamespaceId::Tables, "Customer").is_none());
    }

    // -------------------------------------------------------------------
    // The workspace type-name memo is case-sensitive
    // -------------------------------------------------------------------

    /// An index that answers `Found` for exactly one **as-written** spelling of
    /// one class, and `NotFound` for every other spelling of the same name.
    ///
    /// That is not a contrived shape — it is what a real
    /// [`BatchIndex`](oxabl_index::BatchIndex) does over a case-sensitive
    /// filesystem: the search derives a relative path from the name as written,
    /// so `MyApp.Cache` finds `MyApp/Cache.cls` and `myapp.cache` does not. A
    /// stub is used rather than the real index because `oxabl_index` depends on
    /// this crate, and because the point under test is the memo *above* the
    /// index, not the search below it.
    struct OneSpellingIndex {
        /// The one spelling that resolves, compared byte-for-byte.
        written: &'static str,
    }

    impl WorkspaceIndex for OneSpellingIndex {
        fn class(&self, name: &IndexName) -> IndexAnswer<std::sync::Arc<ClassDescriptor>> {
            if name.as_written() != self.written {
                return IndexAnswer::NotFound;
            }
            IndexAnswer::Found(std::sync::Arc::new(ClassDescriptor {
                name: name.clone(),
                members_complete: true,
                other_names: Vec::new(),
                is_abstract: false,
                file: IndexedFileId::new(1),
                kind: ClassKind::Class,
                inherits: None,
                implements: Vec::new(),
                imports: Default::default(),
            }))
        }

        fn class_members(
            &self,
            _class: &IndexName,
        ) -> IndexAnswer<std::sync::Arc<crate::ClassMembers>> {
            IndexAnswer::Found(std::sync::Arc::default())
        }

        fn program(&self, _target: &IndexName) -> IndexAnswer<IndexedFileId> {
            IndexAnswer::NotFound
        }

        fn shared_producer(&self, _name: &IndexName) -> IndexAnswer<IndexedFileId> {
            IndexAnswer::NotFound
        }

        fn revision(&self) -> IndexRevision {
            IndexRevision::new(1)
        }
    }

    /// Resolve `source` against [`OneSpellingIndex`] and report, per `NEW`
    /// expression in source order, whether its type name resolved.
    fn new_targets_resolved(source: &str, written: &'static str) -> Vec<bool> {
        let index = OneSpellingIndex { written };
        let schema = Schema::empty();
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        assert!(
            program.errors.is_empty(),
            "fixture must parse cleanly: {:?}",
            program.errors
        );
        let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
            .with_index(&index);
        let stmts = program.statements;
        let (tree, mut symbols, _d, rev) = declare_pass(stmts, &ctx);
        let (refs, _t, _diags, _l) = resolve_pass(stmts, &ctx, &tree, &mut symbols, rev);

        // Collected by walking the statements rather than by iterating `refs`, so
        // the answers come back in the order the file wrote the two `NEW`s — which
        // is the whole variable under test.
        let mut out = Vec::new();
        for stmt in program.stmt_iter(stmts) {
            let StatementKind::Assignment { value, .. } = &stmt.kind else {
                continue;
            };
            if !matches!(program.pools.expr(*value).kind, ExpressionKind::New { .. }) {
                continue;
            }
            out.push(matches!(
                refs.get(program.pools.expr(*value).id),
                Some(Resolution::Resolved(_))
            ));
        }
        out
    }

    /// The memo of the type lookups gives each spelling its own answer, in place and past the
    /// spellings it keeps in place (a long one and the ninth on), and tells two spellings of one
    /// name apart.
    #[test]
    fn the_memo_of_type_lookups_answers_each_spelling_as_it_was_kept() {
        let mut memo = SpellingMemo::default();
        let long = "a".repeat(SPELLING_BYTES_IN_PLACE + 1);
        let mut spellings: Vec<String> = (0..20).map(|i| format!("Pkg.Type{i}")).collect();
        spellings.insert(3, long);
        spellings.push("pkg.type0".to_string());
        let answer = |i: usize| {
            if i.is_multiple_of(2) {
                TypeLookup::NotFound
            } else {
                TypeLookup::Local(SymbolId::new(u32::try_from(i).expect("a few")))
            }
        };
        for (i, raw) in spellings.iter().enumerate() {
            assert_eq!(memo.get(raw), None, "{raw}");
            memo.insert(raw, answer(i));
        }
        assert!(
            !memo.more.is_empty(),
            "some spellings are past the ones in place"
        );
        for (i, raw) in spellings.iter().enumerate() {
            assert_eq!(memo.get(raw), Some(answer(i)), "{raw}");
        }
        assert_eq!(memo.get("Pkg.Type"), None);
        assert_eq!(memo.get("PKG.TYPE0"), None);
    }

    /// The resolve-level mirror of `oxabl_index`'s
    /// `a_miss_under_one_spelling_does_not_poison_another`. The lower memo keys on
    /// the as-written spelling; a memo above it that folds the key would undo
    /// that, and this is the test that says so.
    #[test]
    fn a_type_lookup_miss_under_one_spelling_does_not_poison_another() {
        // The miss first. If `type_lookups` folded its key, the `myapp.cache`
        // miss would be served to `MyApp.Cache` and the second `NEW` would fail.
        let miss_first = "DEFINE VARIABLE v-a AS CHARACTER NO-UNDO.\n\
                          v-a = NEW myapp.cache().\n\
                          v-a = NEW MyApp.Cache().\n";
        assert_eq!(
            new_targets_resolved(miss_first, "MyApp.Cache"),
            vec![false, true],
            "the spelling that matches the filesystem resolves even when a \
             different spelling of the same name missed first"
        );

        // And the reverse order, which passes even with a folded key — included so
        // the pair shows the asymmetry is the bug rather than the fixture.
        let hit_first = "DEFINE VARIABLE v-a AS CHARACTER NO-UNDO.\n\
                         v-a = NEW MyApp.Cache().\n\
                         v-a = NEW myapp.cache().\n";
        assert_eq!(
            new_targets_resolved(hit_first, "MyApp.Cache"),
            vec![true, false],
            "and a recorded hit is likewise not handed to the spelling that \
             genuinely misses"
        );
    }
}

#[cfg(test)]
mod class_site_guard_tests {
    use super::*;
    use crate::{ClassDescriptor, ClassMembers, IndexRevision, WorkspaceIndex};
    use oxabl_common::FileId;
    use oxabl_schema::Schema;
    use std::sync::Arc;

    /// An index that knows no class and no program: every lookup is a miss.
    struct EmptyIndex;

    impl WorkspaceIndex for EmptyIndex {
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
            IndexRevision::new(1)
        }
    }

    /// Two databases, `dba` and `dbb`, that each have a table `acct`.
    fn two_databases() -> Schema {
        use oxabl_schema::{DatabaseFile, DatabaseFiles, SchemaLoader};
        let mut fs = oxabl_workspace::InMemoryFileSystem::new();
        let databases: Vec<DatabaseFiles> = ["dba", "dbb"]
            .into_iter()
            .zip([FileId::new(1), FileId::new(2)])
            .map(|(name, id)| {
                let path = std::path::PathBuf::from(format!("/{name}.df"));
                fs.insert(path.clone(), "ADD TABLE \"acct\"\n".to_string());
                DatabaseFiles {
                    name: name.to_string(),
                    files: vec![DatabaseFile { id, path }],
                }
            })
            .collect();
        let (schema, diagnostics) = SchemaLoader::load_databases(&databases, &[], &fs);
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        schema
    }

    // A name that two databases give is still a table, never a class to look up.
    #[test]
    fn a_table_of_two_databases_is_no_class_receiver() {
        let schema = two_databases();
        let program_source = "";
        let tokens = oxabl_lexer::tokenize(program_source);
        let program = oxabl_parser::Parser::new(&tokens, program_source).parse_program();
        let ctx = AnalysisContext::new(FileId::UNKNOWN, program_source, &schema, &program.pools)
            .with_index(&EmptyIndex);
        let (tree, mut symbols, _, _) = declare_pass(program.statements, &ctx);
        let mut walker = ResolveWalker::new(&ctx, &tree, &mut symbols, program.statements);
        for receiver in ["acct.k", "dba.acct.k"] {
            assert!(
                walker.receiver_is_no_class(receiver, ScopeId::ROOT),
                "{receiver}"
            );
        }
        assert!(!walker.receiver_is_no_class("other.k", ScopeId::ROOT));
    }

    // The same when the index does have a class of the dotted name.
    #[test]
    fn a_field_of_a_table_of_two_databases_is_not_looked_up_as_a_class() {
        let schema = two_databases();
        let source = "MESSAGE acct.k:DATA-TYPE other.k:DATA-TYPE.\n";
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        assert!(program.errors.is_empty(), "{:?}", program.errors);
        let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
            .with_dropped_ranges(&program.dropped_ranges)
            .with_index(&AnyClass);
        let (tree, mut symbols, _, rev) = declare_pass(program.statements, &ctx);
        resolve_pass(program.statements, &ctx, &tree, &mut symbols, rev);
        let looked_up: Vec<&str> = symbols
            .class_lookups()
            .map(|(name, _)| name.as_str())
            .collect();
        assert!(looked_up.contains(&"other.k"), "{looked_up:?}");
        assert!(!looked_up.contains(&"acct.k"), "{looked_up:?}");
    }

    /// An index that has a class of every name.
    struct AnyClass;

    impl WorkspaceIndex for AnyClass {
        fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>> {
            IndexAnswer::Found(Arc::new(ClassDescriptor {
                name: name.clone(),
                members_complete: true,
                is_abstract: false,
                file: IndexedFileId::new(1),
                kind: crate::ClassKind::Class,
                inherits: None,
                implements: Vec::new(),
                imports: Default::default(),
                other_names: Vec::new(),
            }))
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
            IndexRevision::new(1)
        }
    }

    /// The folded names of every class lookup recorded for `source`, analysed with
    /// an empty context source. With nothing to scan, only the scope tree can tell
    /// a receiver from a class.
    fn recorded_class_names(source: &str) -> Vec<String> {
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        assert!(program.errors.is_empty(), "{:?}", program.errors);
        let schema = Schema::empty();
        let ctx = AnalysisContext::new(FileId::UNKNOWN, "", &schema, &program.pools)
            .with_index(&EmptyIndex);
        let stmts = program.statements;
        let (tree, mut symbols, _d, rev) = declare_pass(stmts, &ctx);
        resolve_pass(stmts, &ctx, &tree, &mut symbols, rev);
        let mut names: Vec<String> = symbols
            .class_lookups()
            .map(|(name, _)| name.as_str().to_string())
            .collect();
        names.sort();
        names
    }

    #[test]
    fn builtin_lookup_uses_imports_even_without_an_index() {
        let source = "USING OpenEdge.Core.*.\n";
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        assert!(program.errors.is_empty(), "{:?}", program.errors);
        let schema = Schema::empty();
        for indexed in [false, true] {
            let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools);
            let ctx = if indexed {
                ctx.with_index(&EmptyIndex)
            } else {
                ctx
            };
            let (tree, mut symbols, _, _) = declare_pass(program.statements, &ctx);
            let mut walker = ResolveWalker::new(&ctx, &tree, &mut symbols, program.statements);
            walker.collect_using_imports(program.statements);
            for raw in [
                "String",
                "Progress.Lang.AppError",
                "Progress.IO.InputStream",
                "pRoGrEsS.LaNg.SoapFaultError",
                "Progress.Collections.HashMap<CHARACTER,INTEGER>",
                "Progress.Data.DataType",
                "Progress.Lang.Error",
            ] {
                assert!(
                    matches!(
                        walker.resolve_type_name(raw, ScopeId::ROOT, VirtualSpan::new(0, 1)),
                        TypeLookup::Builtin(_) | TypeLookup::BuiltinSure(_)
                    ),
                    "indexed={indexed}: {raw}"
                );
            }
            assert_eq!(
                walker.resolve_type_name("myapp.Absent", ScopeId::ROOT, VirtualSpan::new(0, 1)),
                if indexed {
                    TypeLookup::NotFound
                } else {
                    TypeLookup::NotLooked
                }
            );
        }
    }

    #[test]
    fn imported_builtin_constructors_resolve_to_the_built_in_type_without_dependency_sites() {
        for indexed in [false, true] {
            let source = "USING Ccs.Common.*.\nMESSAGE NEW Application().\n";
            let tokens = oxabl_lexer::tokenize(source);
            let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
            assert!(program.errors.is_empty(), "{:?}", program.errors);
            let schema = Schema::empty();
            let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools);
            let ctx = if indexed {
                ctx.with_index(&EmptyIndex)
            } else {
                ctx
            };
            let sem = crate::analyze_file(program.statements, &ctx);
            assert!(sem.symbols.class_sites().is_empty());
            assert_eq!(sem.symbols.class_lookups().count(), 0);
            // The first candidate spelling is the one that was looked up, so the answer is
            // sure: the reference is the symbol of the built-in type.
            let catalog = Catalog::shipped();
            assert!(
                sem.references.iter().any(|(_, resolution)| matches!(
                    resolution,
                    Resolution::Resolved(sym)
                        if sem.symbols.builtin_class(*sym)
                            .is_some_and(|ty| catalog.ty(ty).name() == "Ccs.Common.Application")
                )),
                "indexed={indexed}: {:?}",
                sem.references
            );
        }
    }

    #[test]
    fn a_receiver_bound_as_a_frame_is_no_missing_class() {
        assert_eq!(
            recorded_class_names("USING orders.*.\nDEFINE FRAME f-main.\nf-main:HIDDEN = YES.\n"),
            Vec::<String>::new()
        );
    }

    #[test]
    fn an_unbound_receiver_is_still_a_missing_class() {
        assert_eq!(
            recorded_class_names("USING orders.*.\nf-other:HIDDEN = YES.\n"),
            vec!["f-other".to_string()]
        );
    }

    #[test]
    fn a_bare_progress_lang_name_is_no_missing_class_but_a_typo_is() {
        assert_eq!(
            recorded_class_names(
                "DEFINE VARIABLE v-obj AS Object NO-UNDO.\nDEFINE VARIABLE v-typo AS Objekt NO-UNDO.\n"
            ),
            vec!["objekt".to_string()]
        );
    }

    #[test]
    fn an_explicit_import_of_a_lang_name_is_the_files_to_answer_for() {
        assert_eq!(
            recorded_class_names("USING pkg.Error.\nDEFINE VARIABLE v-err AS Error NO-UNDO.\n"),
            vec!["pkg.error".to_string()]
        );
    }
}

#[cfg(test)]
mod db_qualifier_tests {
    use super::strip_db_qualifier;

    #[test]
    fn a_two_part_name_loses_its_database() {
        assert_eq!(strip_db_qualifier("dictdb._file"), Some("_file"));
        assert_eq!(strip_db_qualifier("sports.Customer"), Some("Customer"));
    }

    #[test]
    fn a_bare_name_is_left_alone() {
        // `None` means "nothing to strip", so the caller's own lookup stands.
        assert_eq!(strip_db_qualifier("_file"), None);
        assert_eq!(strip_db_qualifier("Customer"), None);
    }

    #[test]
    fn a_longer_chain_is_declined() {
        // `db.table.field` never reaches a table lookup as one name, and
        // guessing which part is the table would be worse than declining.
        assert_eq!(strip_db_qualifier("dictdb._file._File-Name"), None);
    }

    #[test]
    fn a_malformed_name_is_declined() {
        assert_eq!(strip_db_qualifier("."), None);
        assert_eq!(strip_db_qualifier(".Customer"), None);
        assert_eq!(strip_db_qualifier("dictdb."), None);
        assert_eq!(strip_db_qualifier(""), None);
    }
}

#[cfg(test)]
mod preproc_arm_tests {
    use super::*;
    use oxabl_common::FileId;
    use oxabl_schema::Schema;

    /// `SEM0001` messages from the declare pass over `source`, preprocessing off.
    fn sem0001_messages(source: &str) -> Vec<String> {
        let schema = Schema::empty();
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools);
        assert!(
            program.errors.is_empty(),
            "fixture must parse cleanly: {:?}",
            program.errors
        );
        let (_, _, diags, _) = declare_pass(program.statements, &ctx);
        diags
            .into_iter()
            .filter(|d| d.code.0 == diagnostics::SEM0001)
            .map(|d| d.message)
            .collect()
    }

    #[test]
    fn a_table_for_direction_in_both_preproc_arms_is_not_a_duplicate() {
        let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD f AS INTEGER.\n\
                   DEFINE INPUT PARAMETER TABLE FOR tt.\n\
                   &IF DEFINED(X) <> 0 &THEN\n\
                   DEFINE OUTPUT PARAMETER TABLE FOR tt APPEND.\n\
                   &ELSE\n\
                   DEFINE OUTPUT PARAMETER TABLE FOR tt.\n\
                   &ENDIF\n";
        assert_eq!(sem0001_messages(src), Vec::<String>::new());
    }

    #[test]
    fn a_dataset_for_direction_in_both_preproc_arms_is_not_a_duplicate() {
        let head = "DEFINE TEMP-TABLE tt NO-UNDO FIELD f AS INTEGER.\n\
                    DEFINE DATASET ds FOR tt.\n";
        for (first, arms) in [
            (
                "DEFINE INPUT PARAMETER DATASET FOR ds.\n",
                ["OUTPUT", "OUTPUT"],
            ),
            ("", ["INPUT", "INPUT"]),
        ] {
            let src = format!(
                "{head}{first}&IF DEFINED(X) <> 0 &THEN\n\
                 DEFINE {} PARAMETER DATASET FOR ds.\n\
                 &ELSE\n\
                 DEFINE {} PARAMETER DATASET FOR ds.\n\
                 &ENDIF\n",
                arms[0], arms[1]
            );
            assert_eq!(sem0001_messages(&src), Vec::<String>::new(), "{src}");
        }
    }

    #[test]
    fn a_direction_repeated_in_one_arm_is_a_duplicate() {
        let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD f AS INTEGER.\n\
                   &IF DEFINED(X) <> 0 &THEN\n\
                   DEFINE INPUT PARAMETER TABLE FOR tt.\n\
                   DEFINE OUTPUT PARAMETER TABLE FOR tt.\n\
                   DEFINE OUTPUT PARAMETER TABLE FOR tt.\n\
                   &ENDIF\n";
        assert_eq!(sem0001_messages(src).len(), 1);
    }

    #[test]
    fn a_table_for_and_a_dataset_for_of_one_name_are_a_duplicate() {
        let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD f AS INTEGER.\n\
                   DEFINE INPUT PARAMETER TABLE FOR tt.\n\
                   DEFINE OUTPUT PARAMETER DATASET FOR tt.\n";
        assert_eq!(sem0001_messages(src).len(), 1);
    }

    #[test]
    fn same_stream_in_both_preproc_arms_is_not_a_duplicate() {
        let src =
            "&IF DEFINED(F) <> 0 &THEN\nDEFINE STREAM sOut.\n&ELSE\nDEFINE STREAM sOut.\n&ENDIF\n";
        assert!(sem0001_messages(src).is_empty());
    }

    #[test]
    fn same_variable_in_both_preproc_arms_is_not_a_duplicate() {
        let src = "&IF DEFINED(F) <> 0 &THEN\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ELSE\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ENDIF\n";
        assert!(sem0001_messages(src).is_empty());
    }

    #[test]
    fn same_variable_in_three_preproc_arms_is_not_a_duplicate() {
        let src = "&IF DEFINED(A) <> 0 &THEN\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ELSEIF DEFINED(B) <> 0 &THEN\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ELSE\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ENDIF\n";
        assert!(sem0001_messages(src).is_empty());
    }

    #[test]
    fn duplicate_inside_one_preproc_arm_still_fires() {
        let src = "&IF DEFINED(F) <> 0 &THEN\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ENDIF\n";
        assert_eq!(sem0001_messages(src).len(), 1);
    }

    #[test]
    fn preproc_arm_declaration_colliding_with_outside_one_still_fires() {
        let src = "DEFINE VARIABLE v AS INTEGER NO-UNDO.\n&IF DEFINED(F) <> 0 &THEN\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ELSE\nDEFINE VARIABLE w AS INTEGER NO-UNDO.\n&ENDIF\n";
        assert_eq!(sem0001_messages(src).len(), 1);
    }

    #[test]
    fn declaration_after_preproc_if_collides_with_an_arm_declaration() {
        let src = "&IF DEFINED(F) <> 0 &THEN\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ELSE\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ENDIF\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n";
        assert_eq!(sem0001_messages(src).len(), 1);
    }

    #[test]
    fn same_variable_in_nested_preproc_arms_is_not_a_duplicate() {
        let src = "&IF DEFINED(A) <> 0 &THEN\n&IF DEFINED(B) <> 0 &THEN\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ELSE\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ENDIF\n&ELSE\nDEFINE VARIABLE v AS INTEGER NO-UNDO.\n&ENDIF\n";
        assert!(sem0001_messages(src).is_empty());
    }

    #[test]
    fn same_method_in_both_preproc_arms_is_not_a_duplicate() {
        let src = "CLASS Foo:\n&IF DEFINED(F) <> 0 &THEN\nMETHOD PUBLIC VOID Bar():\nEND METHOD.\n&ELSE\nMETHOD PUBLIC VOID Bar():\nEND METHOD.\n&ENDIF\nEND CLASS.\n";
        assert!(sem0001_messages(src).is_empty());
    }

    #[test]
    fn duplicate_method_inside_one_preproc_arm_still_fires() {
        let src = "CLASS Foo:\n&IF DEFINED(F) <> 0 &THEN\nMETHOD PUBLIC VOID Bar():\nEND METHOD.\nMETHOD PUBLIC VOID Bar():\nEND METHOD.\n&ENDIF\nEND CLASS.\n";
        assert_eq!(sem0001_messages(src).len(), 1);
    }
}

#[cfg(test)]
mod folded_atom_tests {
    use super::fold_atom;
    use oxabl_lexer::oxabl_atom::OxablAtom;

    #[test]
    fn memoized_folding_matches_interning_after_collisions_and_across_threads() {
        std::thread::scope(|scope| {
            for _ in 0..4 {
                scope.spawn(|| {
                    for round in 0..2 {
                        for i in 0..5000 {
                            let name = format!("Variable-{i}-Round-{round}");
                            assert_eq!(
                                fold_atom(&name),
                                OxablAtom::from(name.to_ascii_lowercase())
                            );
                            assert_eq!(fold_atom(&name.to_uppercase()), fold_atom(&name));
                        }
                    }
                    for name in ["", "INTEGER", "École", &"A".repeat(64), &"A".repeat(65)] {
                        assert_eq!(fold_atom(name), OxablAtom::from(name.to_ascii_lowercase()));
                    }
                });
            }
        });
    }
}

#[cfg(test)]
mod unmodelled_names_tests {
    use super::{RecordNames, header_names, opens_with_end};

    #[test]
    fn the_lexing_shortcut_only_skips_text_that_names_nothing() {
        for text in [
            "",
            ":",
            ".",
            " :\n  FOR EACH b:",
            ".\n",
            "\t. x",
            ":x",
            "::x",
            ".5",
            ".x",
            "a:",
            " OF b:",
            ":/* c */ x",
            "~\n:",
        ] {
            let lexed = header_names(
                oxabl_lexer::Lexer::new(text).peekable(),
                text,
                0,
                RecordNames::Bare,
            );
            if opens_with_end(text) {
                assert!(lexed.is_empty(), "{text:?}");
            }
        }
        assert!(opens_with_end(" :\n  FOR EACH b:"));
        assert!(opens_with_end("."));
        assert!(!opens_with_end(":x"));
        assert!(!opens_with_end(".5"));
    }
}

#[cfg(test)]
mod block_definition_tests {
    use super::*;
    use oxabl_common::FileId;
    use oxabl_schema::Schema;

    /// The scope kind each symbol of `kinds` is declared in, by name.
    fn declared_in(source: &str, kinds: &[SymbolKind]) -> Vec<(String, ScopeKind)> {
        let schema = Schema::empty();
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools);
        assert!(program.errors.is_empty(), "{:?}", program.errors);
        let (tree, symbols, _, _) = declare_pass(program.statements, &ctx);
        let mut found: Vec<(String, ScopeKind)> = symbols
            .iter()
            .filter(|(_, sym)| kinds.contains(&sym.kind))
            .map(|(_, sym)| (sym.name.to_string(), tree.get(sym.declared_in).kind()))
            .collect();
        found.sort_by(|a, b| a.0.cmp(&b.0));
        found
    }

    /// Streams, datasets, data-sources and procedures written in a block are
    /// declared in the routine around it, as the other definitions are.
    #[test]
    fn stream_dataset_data_source_and_procedure_in_a_block_bind_to_the_routine() {
        let source = "DO:\n\
                      DEFINE STREAM s-out.\n\
                      DEFINE TEMP-TABLE tt NO-UNDO FIELD a AS INTEGER.\n\
                      DEFINE DATASET ds FOR tt.\n\
                      DEFINE QUERY q FOR tt.\n\
                      DEFINE DATA-SOURCE src FOR QUERY q.\n\
                      PROCEDURE inner:\n\
                      END PROCEDURE.\n\
                      END.\n";
        let kinds = [
            SymbolKind::Stream,
            SymbolKind::Dataset,
            SymbolKind::DataSource,
            SymbolKind::Procedure,
        ];
        assert_eq!(
            declared_in(source, &kinds),
            [
                ("ds".to_string(), ScopeKind::File),
                ("inner".to_string(), ScopeKind::File),
                ("s-out".to_string(), ScopeKind::File),
                ("src".to_string(), ScopeKind::File),
            ]
        );
    }
}

#[cfg(test)]
mod class_shaped_run_tests {
    use super::class_shaped_runs;

    fn runs(text: &str) -> Vec<(&str, bool)> {
        class_shaped_runs(text)
            .into_iter()
            .map(|run| (&text[run.name], run.is_constructor))
            .collect()
    }

    #[test]
    fn a_trailing_block_header_colon_is_not_a_receiver() {
        for text in [
            "FOR EACH item NO-LOCK BREAK BY item_code:",
            "FOR EACH item NO-LOCK USE-INDEX by_code:",
            "FOR EACH item NO-LOCK BY sort_a BY sort_b: /* comment */",
            "FOR EACH item NO-LOCK ON ERROR UNDO outer_lbl, NEXT outer_lbl:",
            "BREAK BY a.b + \" \" + c.d:",
            "outer_lbl: DO:",
            "outer_lbl: FOR EACH item:",
            "outer_lbl: REPEAT:",
        ] {
            assert_eq!(runs(text), Vec::<(&str, bool)>::new(), "{text}");
        }
    }

    #[test]
    fn a_member_after_the_colon_is_a_receiver() {
        for text in [
            "UnknownClass:StaticMethod()",
            "UnknownClass:\n  StaticMethod()",
            "MyClass:Do()",
            "obj:attr",
            "pkg.Unknown:Member",
            "Foo: /* comment */ Bar()",
        ] {
            let found = runs(text);
            assert_eq!(found.len(), 1, "{text}: {found:?}");
            assert!(!found[0].1, "{text}");
        }
    }

    #[test]
    fn a_literal_suffix_is_not_a_receiver() {
        assert!(runs("\"abc\":U").is_empty());
        assert!(runs("02/01/2026:FORMAT").is_empty());
    }
}

#[cfg(test)]
#[path = "resolve_member_tests.rs"]
mod member_tests;

#[cfg(test)]
#[path = "resolve_builtin_tests.rs"]
mod builtin_tests;
