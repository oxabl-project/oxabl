//! Facts that one registry run computes once for several rules.

use std::cell::{Cell, OnceCell};

use crate::rules::class_buffer::ClassBuffers;
use crate::rules::expression_index::ExpressionIndex;
use crate::rules::record_state::Statements;
use crate::rules::statement_index::StatementIndex;

use oxabl_ast::{Span, StmtList};
use oxabl_effects::{Detail, EffectOptions, FileEffects};
use oxabl_flow::{FileFlow, FileInput, FlowOptions};
use oxabl_handles::FileHandles;
use oxabl_index::calls::FileCalls;
use oxabl_index::contracts::{ContractFinding, ContractInput, class_contracts};
use oxabl_nulls::{FileNulls, NullOptions};
use oxabl_scope::{
    FileScopes, Inherited, InheritedKind, InheritedRecord, InheritedTable, ScopeOptions,
};
use oxabl_semantic::{AnalysisContext, InheritedBinding};

/// What the rules of one [`Registry::run_where`](crate::Registry::run_where)
/// share. Each fact is computed on first use, so a run that enables no rule
/// that needs it pays nothing.
#[derive(Default)]
pub struct RunShared<'a> {
    summaries: Option<&'a dyn CalleeSummaries>,
    deprecations: Option<&'a dyn DeprecatedUses>,
    /// The scopes will be analysed: the CFGs of every unit serve the dynamic
    /// objects too.
    share_flow: Cell<bool>,
    handles: OnceCell<FileHandles>,
    tokens: OnceCell<Vec<oxabl_lexer::Token>>,
    calls: OnceCell<FileCalls>,
    contracts: OnceCell<Vec<ContractFinding>>,
    flow: OnceCell<FileFlow>,
    scopes: OnceCell<FileScopes>,
    effects: OnceCell<FileEffects>,
    /// Whether a rule of the run reads field facts. Set before the effects
    /// are first asked for; a run that sets nothing gets them.
    skip_fields: Cell<bool>,
    nulls: OnceCell<FileNulls>,
    class_buffers: OnceCell<Option<ClassBuffers>>,
    statements: OnceCell<Statements>,
    expressions: OnceCell<ExpressionIndex>,
    statement_lists: OnceCell<StatementIndex>,
    null_values: OnceCell<FileNulls>,
    null_fields: OnceCell<FileNulls>,
}

/// What a lint run knows of the programs that a file runs.
pub trait CalleeSummaries {
    /// Whether the callee of the call at `at`, one of `calls` of the file, is
    /// known to write no database record.
    fn callee_writes_nothing(&self, at: u32, calls: &FileCalls) -> bool;
}

/// What a lint run knows of the doc comments of the declarations that a file
/// uses.
pub trait DeprecatedUses {
    /// Each use of a deprecated declaration that is a finding, in source order.
    fn deprecated_uses(&self) -> Vec<DeprecatedUse>;
}

/// A use of a deprecated declaration.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DeprecatedUse {
    /// The name at the use, in the expanded text.
    pub span: Span,
    pub name: String,
    pub since: Option<String>,
    pub message: Option<String>,
}

impl<'a> RunShared<'a> {
    /// Supply the uses of deprecated declarations of this file.
    pub fn with_deprecations(mut self, uses: &'a dyn DeprecatedUses) -> Self {
        self.deprecations = Some(uses);
        self
    }

    /// The uses of deprecated declarations; none when no client reads them.
    pub(crate) fn deprecated_uses(&self) -> Vec<DeprecatedUse> {
        self.deprecations
            .map(DeprecatedUses::deprecated_uses)
            .unwrap_or_default()
    }

    /// Supply cross-file summaries for this file.
    pub fn with_summaries(mut self, summaries: &'a dyn CalleeSummaries) -> Self {
        self.summaries = Some(summaries);
        self
    }

    /// Note whether a rule of the run reads field facts of the effects
    /// ([`FileEffects::field_uses`] and its siblings, [`Effect::fields`],
    /// [`Effect::joins`]). When none does, [`effects`](Self::effects) keeps the
    /// table level only and the run pays nothing for the fields. A run that
    /// never says gets them.
    pub fn fields_read(&self, read: bool) {
        self.skip_fields.set(!read);
    }

    /// Note whether the run will analyse the scopes too.
    pub(crate) fn share_flow(&self, scopes: bool) {
        self.share_flow.set(scopes);
    }

    /// Whether the callee of the call at this site is known to write no
    /// database record. `false` with no summaries.
    pub fn callee_writes_nothing(&self, at: u32, program: StmtList, ctx: &AnalysisContext) -> bool {
        self.summaries
            .is_some_and(|s| s.callee_writes_nothing(at, self.calls(program, ctx)))
    }

    /// The expressions of the file by kind, from one walk.
    pub(crate) fn expressions(&self, program: StmtList, ctx: &AnalysisContext) -> &ExpressionIndex {
        self.expressions
            .get_or_init(|| ExpressionIndex::of(program, ctx.pools))
    }

    /// The statements of the file, from one walk for every rule that reads
    /// them.
    pub(crate) fn statement_lists(
        &self,
        program: StmtList,
        ctx: &AnalysisContext,
    ) -> &StatementIndex {
        self.statement_lists
            .get_or_init(|| StatementIndex::of(program, ctx.pools))
    }

    /// Each statement with the records and references it holds.
    pub(crate) fn statements(&self, program: StmtList, ctx: &AnalysisContext) -> &Statements {
        self.statements.get_or_init(|| {
            let statements = self.statement_lists(program, ctx);
            Statements::new(statements, ctx.pools, self.scopes(program, ctx))
        })
    }

    /// The class default buffers of a class file, analysed once.
    pub(crate) fn class_buffers(
        &self,
        program: StmtList,
        ctx: &AnalysisContext,
    ) -> Option<&ClassBuffers> {
        self.class_buffers
            .get_or_init(|| ClassBuffers::of(program, ctx, self))
            .as_ref()
    }

    /// The dynamic objects of the file, analysed once.
    pub fn handles(&self, program: StmtList, ctx: &AnalysisContext) -> &FileHandles {
        self.handles.get_or_init(|| {
            if self.share_flow.get() || self.flow.get().is_some() {
                let flow = self.flow(program, ctx);
                return oxabl_handles::analyze_flow(
                    FileInput::new(program, ctx.pools, ctx.source, ctx.tokens),
                    flow,
                );
            }
            oxabl_handles::analyze_tokens(
                FileInput::new(program, ctx.pools, ctx.source, ctx.tokens),
                &FlowOptions::default(),
            )
        })
    }

    /// The buffer scopes, transaction blocks and record reads of the file,
    /// analysed once against the context's schema (none when it is not
    /// loaded).
    pub fn scopes(&self, program: StmtList, ctx: &AnalysisContext) -> &FileScopes {
        self.scopes.get_or_init(|| {
            let options = scope_options(ctx);
            let schema = ctx.schema_loaded.then_some(ctx.schema);
            oxabl_scope::analyze_flow_inherited(
                FileInput::new(program, ctx.pools, ctx.source, self.tokens(ctx)),
                self.flow(program, ctx),
                schema,
                &options,
                &inherited(program, ctx),
            )
        })
    }

    /// The database effects of the file, analysed once over
    /// [`scopes`](Self::scopes). A registry run keeps the field facts only
    /// when an enabled rule reads them (see [`FnRule::over_field_effects`]);
    /// without it, `FileEffects::tables_only` is true.
    ///
    /// [`FnRule::over_field_effects`]: crate::FnRule::over_field_effects
    pub fn effects(&self, program: StmtList, ctx: &AnalysisContext) -> &FileEffects {
        self.effects.get_or_init(|| self.make_effects(program, ctx))
    }

    /// [`effects`](Self::effects) by value, for a run that reads nothing more.
    pub fn into_effects(mut self, program: StmtList, ctx: &AnalysisContext) -> FileEffects {
        match self.effects.take() {
            Some(effects) => effects,
            None => self.make_effects(program, ctx),
        }
    }

    fn make_effects(&self, program: StmtList, ctx: &AnalysisContext) -> FileEffects {
        let scopes = self.scopes(program, ctx);
        let tokens = self.tokens(ctx);
        let calls = self.calls(program, ctx);
        let schema = ctx.schema_loaded.then_some(ctx.schema);
        oxabl_effects::analyze_file(
            program,
            ctx.pools,
            ctx.source,
            tokens,
            self.flow(program, ctx),
            scopes,
            calls,
            schema,
            &EffectOptions {
                elided: ctx.elided,
                fragment: ctx.source_context.is_include_fragment(),
                detail: if self.skip_fields.get() {
                    Detail::Tables
                } else {
                    Detail::Fields
                },
            },
        )
    }

    /// The calls the file makes and what each one calls, extracted once.
    pub fn calls(&self, program: StmtList, ctx: &AnalysisContext) -> &FileCalls {
        self.calls
            .get_or_init(|| FileCalls::extract(program, ctx.pools, ctx.source, self.tokens(ctx)))
    }

    /// The failed finds of the file and the field references they reach,
    /// analysed once over [`scopes`](Self::scopes).
    pub fn nulls(&self, program: StmtList, ctx: &AnalysisContext) -> &FileNulls {
        self.nulls.get_or_init(|| {
            oxabl_nulls::analyze_file(
                ctx.source,
                self.tokens(ctx),
                self.flow(program, ctx),
                self.scopes(program, ctx),
                &NullOptions { elided: ctx.elided },
            )
        })
    }

    /// The uses of locals that may hold `?`, analysed once and apart from
    /// [`nulls`](Self::nulls). No rule reads the value facts, so the answer
    /// has none.
    pub fn null_values(&self, program: StmtList, ctx: &AnalysisContext) -> &FileNulls {
        self.null_values.get_or_init(|| {
            oxabl_nulls::analyze_value_uses(
                FileInput::new(program, ctx.pools, ctx.source, self.tokens(ctx)),
                self.flow(program, ctx),
                self.scopes(program, ctx),
                &NullOptions { elided: ctx.elided },
            )
        })
    }

    /// The uses of database fields the loaded schema starts at `?`, analysed
    /// once and apart from [`null_values`](Self::null_values). Empty when no
    /// schema is loaded.
    pub fn null_fields(&self, program: StmtList, ctx: &AnalysisContext) -> &FileNulls {
        self.null_fields.get_or_init(|| {
            if !ctx.schema_loaded {
                return FileNulls::default();
            }
            oxabl_nulls::analyze_fields(
                FileInput::new(program, ctx.pools, ctx.source, self.tokens(ctx)),
                self.flow(program, ctx),
                &oxabl_nulls::FieldSources {
                    scopes: self.scopes(program, ctx),
                    schema: ctx.schema,
                },
                &NullOptions { elided: ctx.elided },
            )
        })
    }

    /// The broken class contracts of the file, found once. None when the
    /// parse recovered from an error.
    pub(crate) fn contracts(&self, program: StmtList, ctx: &AnalysisContext) -> &[ContractFinding] {
        self.contracts.get_or_init(|| {
            if ctx.parse_recovered {
                return Vec::new();
            }
            class_contracts(&ContractInput {
                statements: program,
                pools: ctx.pools,
                tokens: self.tokens(ctx),
                source: ctx.source,
                elided: ctx.elided,
                elided_includes: ctx.elided_includes,
                index: ctx.index,
                builtin_catalog_behind: ctx.builtin_catalog_behind,
            })
        })
    }

    pub(crate) fn tokens<'s>(&'s self, ctx: &'s AnalysisContext) -> &'s [oxabl_lexer::Token] {
        if !ctx.tokens.is_empty() {
            return ctx.tokens;
        }
        self.tokens
            .get_or_init(|| oxabl_lexer::tokenize(ctx.source))
    }

    pub(crate) fn flow(&self, program: StmtList, ctx: &AnalysisContext) -> &FileFlow {
        self.flow.get_or_init(|| {
            oxabl_flow::build_file_tokens(
                program,
                ctx.pools,
                ctx.source,
                self.tokens(ctx),
                &scope_options(ctx).flow,
            )
        })
    }
}

fn scope_options<'a>(ctx: &AnalysisContext<'a>) -> ScopeOptions<'a> {
    ScopeOptions {
        parse_recovered: ctx.parse_recovered,
        elided: ctx.elided,
        elided_includes: ctx.elided_includes,
        fragment: ctx.source_context.is_include_fragment(),
        dropped: ctx.dropped_ranges,
        ..ScopeOptions::default()
    }
}

/// The buffers and temp-tables the class of `program` inherits, as the scope
/// analysis names them. Nothing without a workspace index that searches.
fn inherited(program: StmtList, ctx: &AnalysisContext) -> Inherited {
    // An index with nowhere to search answers every class with a miss: that is
    // no sign that a superclass is missing.
    if !ctx.index_loaded || !ctx.index_searches_paths {
        return Inherited::default();
    }
    let found = oxabl_semantic::inherited_records(program, ctx.pools, ctx.index);
    Inherited {
        opaque: found.opaque,
        records: found
            .records
            .iter()
            .map(|r| InheritedRecord {
                name: r.name.as_atom().to_string(),
                kind: match r.kind {
                    oxabl_semantic::InheritedKind::TempTable => InheritedKind::TempTable,
                    oxabl_semantic::InheritedKind::Buffer => InheritedKind::Buffer,
                },
                table: match &r.binding {
                    InheritedBinding::TempTable(n) => InheritedTable::TempTable(n.clone()),
                    InheritedBinding::Table(n) => InheritedTable::Named(n.clone()),
                    InheritedBinding::Unknown(n) => InheritedTable::Unknown(n.clone()),
                },
            })
            .collect(),
    }
}

/// [`oxabl_scope::analyze_tokens_inherited`] under `ctx`, with the records
/// its class inherits and its tokens when it has them. The rules a registry
/// runs read [`RunShared::scopes`]; this is the entry of a rule run alone.
pub(crate) fn analyze_scopes(program: StmtList, ctx: &AnalysisContext) -> FileScopes {
    let options = scope_options(ctx);
    let schema = ctx.schema_loaded.then_some(ctx.schema);
    let inherited = inherited(program, ctx);
    if ctx.tokens.is_empty() {
        let tokens = oxabl_lexer::tokenize(ctx.source);
        return oxabl_scope::analyze_tokens_inherited(
            FileInput::new(program, ctx.pools, ctx.source, &tokens),
            schema,
            &options,
            &inherited,
        );
    }
    oxabl_scope::analyze_tokens_inherited(
        FileInput::new(program, ctx.pools, ctx.source, ctx.tokens),
        schema,
        &options,
        &inherited,
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_common::FileId;

    #[test]
    fn the_failed_finds_and_the_value_facts_are_computed_apart() {
        let source = "DEFINE VARIABLE d AS DATE NO-UNDO.\nIF d > TODAY THEN MESSAGE 1.\n";
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        let schema = oxabl_schema::Schema::empty();
        let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools);

        let shared = RunShared::default();
        shared.nulls(program.statements, &ctx);
        assert!(shared.null_values.get().is_none());

        let shared = RunShared::default();
        assert_eq!(
            shared.null_values(program.statements, &ctx).values().len(),
            1
        );
        assert!(shared.nulls.get().is_none());
    }
}
