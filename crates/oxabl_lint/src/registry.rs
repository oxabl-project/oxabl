//! The rule registry: rule metadata, rule groups, and the dispatcher that runs
//! an enabled subset under a [`LintSeverityMap`].

use std::fmt;
use std::sync::OnceLock;

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, LintRuleRef, LintSeverityMap, Severity};
use oxabl_effects::FileEffects;
use oxabl_handles::FileHandles;
use oxabl_nulls::FileNulls;
use oxabl_scope::FileScopes;
use oxabl_semantic::{AnalysisContext, Semantic};

use crate::df::DfInput;
use crate::rules::{
    ABLSEC017, ABLSEC018, ABLSEC019, ABLSEC020, ABLSEC021, ABLSEC022, CL001, CL002, CL003, CL004,
    CL005, CL006, CL007, CL008, CL009, CL010, CL011, CL012, CL013, CL014, CL015, DB001, DB002,
    DB005, DB006, DB007, DB008, DB009, DB010, DB011, DB012, DB013, DB014, DB015, DB016, DB017,
    HD001, HD002, HD003, HD004, HD005, IG001, IG002, IG003, LINT0001, LINT0002, LINT0003, LINT0004,
    LINT0005, LINT0006, LINT0007, LINT0008, LINT0009, LINT0010, LINT0011, LK001, LK002, LK003,
    LK004, NL001, NL002, NL003, NL004, NL005, ST001, TX001, TX002, TX003, TX004, TX005, TX006,
    abbreviated_schema_name, assigned_but_never_read, block_var_used_outside, break_group_skipped,
    class_buffer_moved, class_buffer_unpositioned, class_contracts, class_name,
    computed_event_name, condition_false, create_misses_mandatory, create_misses_unique_key,
    credential_stored_plain, database_ambiguous_table, default_lock, delete_not_in_finally,
    descending_inherited, dynamic_invoke, extent_out_of_range, field_after_failed_find,
    find_in_loop, find_not_unique, first_with_by, for_without_each, handle_not_deleted,
    implicit_transaction, lob_field_misuse, lock_outlives_transaction, lock_upgrade_in_loop,
    locked_never_true, member_call_mismatch, memptr_not_freed, metaschema_write, missing_no_undo,
    missing_return, missing_widget_pool, not_on_indexed_logical, nullable_db_field,
    output_overwritten, persistent_procedure_leak, preselect_never_ends,
    procedure_wide_transaction, run_value, scope_widened, sensitive_field_logged,
    sensitive_field_serialized, shared_state, signature_mismatch, super_procedure,
    table_write_policy, transaction_spans_call, transaction_spans_ui, triggers_disabled,
    type_mismatch_assignment, undefined_symbol, unfollowed_handle_call, unknown_in_comparison,
    unknown_member, unknown_propagation, unknown_table_or_field, unknown_use_index,
    unresolved_call, unused_variable, valexp_bypassed, walked_index_changed, where_fails_early,
    whole_index_scan,
};
use crate::rules::{
    DP001, HD006, PF001, PF002, PF003, PF004, PF005, PF006, PF007, PF008, PF009, PF010,
    app_error_without_number, assign_when_order, buffer_compare_mode, deprecated_use, empty_then,
    find_next_not_caught, import_dynamic_extent, json_write_output, memptr_not_resized,
    run_surplus_parenthesis, set_parameter_output, time_format_decimal,
};
use crate::shared::RunShared;

/// Names of the built-in rule groups.
pub mod groups {
    /// The always-on group holding the original `LINT` rules.
    pub const DEFAULT: &str = "default";
    /// Transaction scope rules (`TX`).
    pub const STRICT_TRANSACTIONS: &str = "strict.transactions";
    /// Record lock rules (`LK`).
    pub const STRICT_LOCKS: &str = "strict.locks";
    /// Database access shape rules (`DB`).
    pub const STRICT_ACCESS: &str = "strict.access";
    /// Dynamic object lifetime rules (`HD`).
    pub const STRICT_HANDLES: &str = "strict.handles";
    /// Unknown-value rules (`NL`).
    pub const STRICT_NULLS: &str = "strict.nulls";
    /// Call and shared-state rules (`CL`).
    pub const STRICT_CALLS: &str = "strict.calls";
    /// Calls that make the rename of a procedure or a function refuse (`CL`).
    /// Not in `strict`: such a call is common in correct code.
    pub const RENAME: &str = "rename";
    /// Design rules for `.df` schema files (`DF`).
    pub const SCHEMA: &str = "schema";
    /// Records that break mandatory fields, unique keys and validation (`IG`).
    pub const STRICT_INTEGRITY: &str = "strict.integrity";
    /// Statements that compile and do not do what they show (`PF`).
    pub const STRICT_PITFALLS: &str = "strict.pitfalls";
    /// How database names are written (`ST`).
    pub const STYLE: &str = "style";
    /// What a program may do to the database and its sensitive data (`ABLSEC`).
    pub const SECURITY: &str = "security";
    /// Hidden files, r-code with no source and stale r-code (`BL`).
    pub const RCODE: &str = "rcode";
    /// Uses of deprecated declarations (`DP`).
    pub const DEPRECATION: &str = "deprecation";
}

/// How settled a rule is.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Stability {
    /// Behaviour and code are settled.
    Stable,
    /// May change behaviour, or false-positive more than a stable rule.
    Preview,
}

/// How bad a finding of a security rule is, on the scale of the SARIF property
/// `security-severity`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SecuritySeverity {
    /// Something for a person to look at.
    Review,
    Medium,
    High,
    Critical,
}

impl SecuritySeverity {
    /// The value of the SARIF property.
    pub const fn score(self) -> &'static str {
        match self {
            SecuritySeverity::Review => "3.0",
            SecuritySeverity::Medium => "5.5",
            SecuritySeverity::High => "8.0",
            SecuritySeverity::Critical => "9.5",
        }
    }
}

/// What a rule reads.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum RuleTarget {
    /// An analysed ABL file. Every rule that [`Registry::run_where`] runs.
    Abl,
    /// A `.df` schema file. [`Registry::run_df`] runs these rules, and
    /// [`Registry::run_where`] never does.
    Df,
    /// The files of a project. The caller judges them and makes the findings
    /// ([`rcode`](crate::rcode)); no run of the registry does.
    Project,
}

/// A rule's metadata: everything about it except how it runs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub struct RuleMeta {
    /// Diagnostic code, for example `LINT0002` or `CL001`.
    pub code: &'static str,
    /// Kebab-case name, for example `unused-variable`.
    pub name: &'static str,
    /// The group the rule belongs to.
    pub group: &'static str,
    /// One-line description of what the rule reports.
    pub description: &'static str,
    /// What the finding means and what to do about it, for a reader of the
    /// rule's metadata. Every rule of the `security` group has one.
    pub help: Option<&'static str>,
    /// The SARIF `security-severity` of a rule of the `security` group.
    pub security_severity: Option<SecuritySeverity>,
    /// The severity every diagnostic of the rule is reported at when nothing
    /// configures it.
    pub default_severity: Severity,
    /// How settled the rule is.
    pub stability: Stability,
    /// Whether the rule needs the whole compilation unit, so it is skipped on
    /// an include fragment opened without its includer.
    pub requires_compilation_unit: bool,
    /// Whether the rule's answer depends only on the text of the file a
    /// finding sits in, not on the code around an include. A context-free
    /// finding inside an include can be reported once, in the include. That
    /// text is expanded with no arguments and no includer defines, so a finding
    /// on a statement that an includer can change is lower confidence
    /// ([`fragment`](crate::fragment)).
    pub context_free: bool,
    /// Whether a finding anchored in an include that the include's own run
    /// cannot produce is reported at the `{...}` site in the includer, instead
    /// of being dropped. The rule's answer needs the includer: it creates,
    /// names or frees an object that the include alone does not see.
    pub use_site_in_includer: bool,
    /// What the rule reads. [`RuleMeta::new`] gives [`RuleTarget::Abl`];
    /// [`FnRule::over_df`] gives [`RuleTarget::Df`].
    pub target: RuleTarget,
}

impl RuleMeta {
    /// Metadata for a stable rule reporting at `Warning` that runs on every
    /// file. Adjust with the builder methods.
    pub const fn new(
        code: &'static str,
        name: &'static str,
        group: &'static str,
        description: &'static str,
    ) -> Self {
        RuleMeta {
            code,
            name,
            group,
            description,
            help: None,
            security_severity: None,
            default_severity: Severity::Warning,
            stability: Stability::Stable,
            requires_compilation_unit: false,
            context_free: false,
            use_site_in_includer: false,
            target: RuleTarget::Abl,
        }
    }

    /// Set the default severity.
    pub const fn with_default_severity(mut self, severity: Severity) -> Self {
        self.default_severity = severity;
        self
    }

    /// Set the help text.
    pub const fn with_help(mut self, help: &'static str) -> Self {
        self.help = Some(help);
        self
    }

    /// Set the security severity.
    pub const fn with_security_severity(mut self, severity: SecuritySeverity) -> Self {
        self.security_severity = Some(severity);
        self
    }

    /// Set the stability.
    pub const fn with_stability(mut self, stability: Stability) -> Self {
        self.stability = stability;
        self
    }

    /// Mark the rule as context-free.
    pub const fn context_free(mut self) -> Self {
        self.context_free = true;
        self
    }

    /// Mark the rule's findings in an include as reportable at the use site
    /// when the include's own run cannot produce them.
    pub const fn reported_at_use_site(mut self) -> Self {
        self.use_site_in_includer = true;
        self
    }

    /// Mark the rule as needing the whole compilation unit.
    pub const fn requiring_compilation_unit(mut self) -> Self {
        self.requires_compilation_unit = true;
        self
    }
}

/// A lint rule: metadata plus a run over one analysed file.
///
/// The run receives the same inputs as every built-in rule function. It
/// reports at any severity; the registry remaps every diagnostic to the
/// configured or default severity.
pub trait Rule: Send + Sync {
    /// The rule's metadata.
    fn meta(&self) -> &RuleMeta;

    /// Run the rule over `program` and its semantic model.
    fn run(&self, program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic>;

    /// Whether the rule reads the dynamic objects of the file
    /// ([`RunShared::handles`]). The default is `false`.
    fn reads_handles(&self) -> bool {
        false
    }

    /// Whether the rule reads the buffer scopes of the file
    /// ([`RunShared::scopes`]). When a rule over the dynamic objects runs
    /// before such a rule, the run builds the CFGs of every unit once, for
    /// both. The default is `false`.
    fn reads_scopes(&self) -> bool {
        false
    }

    /// Whether the rule reads the field facts of the file's database effects
    /// ([`oxabl_effects::FileEffects::field_uses`], `record_uses`,
    /// `table_name_uses`, `Effect::fields`, `Effect::joins`). A registry run
    /// computes them only when an enabled rule says so, because they cost
    /// time and memory in every file. A rule that reads them and does not say
    /// so panics at the first read. The default is `false`.
    fn reads_fields(&self) -> bool {
        false
    }

    /// [`run`](Self::run) with the facts that one registry run shares between
    /// rules. The default ignores them.
    fn run_shared(
        &self,
        program: StmtList,
        sem: &Semantic,
        ctx: &AnalysisContext,
        _shared: &RunShared,
    ) -> Vec<Diagnostic> {
        self.run(program, sem, ctx)
    }

    /// Run the rule over one `.df` file. A rule over ABL files keeps the
    /// default, which finds nothing.
    fn run_df(&self, _input: &DfInput<'_>) -> Vec<Diagnostic> {
        Vec::new()
    }
}

/// The signature of a rule written as a plain function.
pub type RuleFn = fn(StmtList, &Semantic, &AnalysisContext) -> Vec<Diagnostic>;

/// The signature of a rule that reads the lifetimes of dynamic objects
/// ([`oxabl_handles`]) and nothing else of the analysis.
pub type HandlesFn = fn(&FileHandles, &AnalysisContext) -> Vec<Diagnostic>;

/// The signature of a rule that reads the buffer scopes, transaction blocks
/// and record locks of the file ([`oxabl_scope`]), with the statements they
/// were found in.
pub type ScopesFn = fn(&FileScopes, StmtList, &AnalysisContext) -> Vec<Diagnostic>;

/// The signature of a rule that reads the database effects of the file
/// ([`oxabl_effects`]) with the scope analysis they were made over.
pub type EffectsFn = fn(&FileEffects, &FileScopes, StmtList, &AnalysisContext) -> Vec<Diagnostic>;

/// The signature of a rule that reads the database effects of the file and
/// the semantic model ([`FnRule::over_effects_semantic`]): the names that the
/// file declares decide what the rule reports or fixes.
pub type EffectsSemFn =
    fn(&FileEffects, &FileScopes, &Semantic, StmtList, &AnalysisContext) -> Vec<Diagnostic>;

/// The signature of a rule over the calls of a file.
pub type CallsFn = fn(StmtList, &Semantic, &AnalysisContext, &RunShared) -> Vec<Diagnostic>;

/// The signature of a rule that reads the null analysis of the file
/// ([`oxabl_nulls`]): its failed finds ([`FnRule::over_nulls`]), its local
/// value facts ([`FnRule::over_null_values`]) or its nullable database fields
/// ([`FnRule::over_null_fields`]), with the scope analysis they were made
/// over.
pub type NullsFn = fn(&FileNulls, &FileScopes, StmtList, &AnalysisContext) -> Vec<Diagnostic>;

/// The signature of a rule over one `.df` file ([`FnRule::over_df`]).
pub type DfFn = fn(&DfInput<'_>) -> Vec<Diagnostic>;

#[derive(Debug, Clone, Copy)]
enum Body {
    Plain(RuleFn),
    Handles(HandlesFn),
    Scopes(ScopesFn),
    Effects(EffectsFn),
    EffectsSemantic(EffectsSemFn),
    FieldEffects(EffectsFn),
    FieldEffectsSemantic(EffectsSemFn),
    Nulls(NullsFn),
    NullValues(NullsFn),
    NullFields(NullsFn),
    Shared(fn(StmtList, &AnalysisContext, &RunShared) -> Vec<Diagnostic>),
    /// [`Body::Shared`] for a rule that reads the field facts of the effects.
    FieldShared(fn(StmtList, &AnalysisContext, &RunShared) -> Vec<Diagnostic>),
    Flow(fn(StmtList, &AnalysisContext, &RunShared) -> Vec<Diagnostic>),
    Calls(CallsFn),
    Df(DfFn),
    Project,
}

/// A [`Rule`] made of metadata and a plain function — how every built-in rule
/// is registered.
#[derive(Debug, Clone, Copy)]
pub struct FnRule {
    meta: RuleMeta,
    body: Body,
}

impl FnRule {
    /// Pair `meta` with `run`.
    pub const fn new(meta: RuleMeta, run: RuleFn) -> Self {
        FnRule {
            meta,
            body: Body::Plain(run),
        }
    }

    /// Pair `meta` with a query over one `.df` file, and make it a
    /// [`RuleTarget::Df`] rule: [`Registry::run_df`] runs it and no run over an
    /// ABL file does.
    pub const fn over_df(mut meta: RuleMeta, check: DfFn) -> Self {
        meta.target = RuleTarget::Df;
        FnRule {
            meta,
            body: Body::Df(check),
        }
    }

    /// Make `meta` a [`RuleTarget::Project`] rule, which no run of the
    /// registry runs.
    pub const fn over_project(mut meta: RuleMeta) -> Self {
        meta.target = RuleTarget::Project;
        FnRule {
            meta,
            body: Body::Project,
        }
    }

    /// Pair `meta` with a query over the file's dynamic objects. One registry
    /// run analyses the file once for every such rule.
    pub const fn over_handles(meta: RuleMeta, check: HandlesFn) -> Self {
        FnRule {
            meta,
            body: Body::Handles(check),
        }
    }

    /// Pair `meta` with a query over the file's buffer scopes, transactions
    /// and locks. One registry run analyses the file once for every such rule.
    pub const fn over_scopes(meta: RuleMeta, check: ScopesFn) -> Self {
        FnRule {
            meta,
            body: Body::Scopes(check),
        }
    }

    /// Pair `meta` with a query over the file's database effects. One
    /// registry run analyses the file once for every such rule, over the same
    /// scope analysis the scope rules read.
    pub const fn over_effects(meta: RuleMeta, check: EffectsFn) -> Self {
        FnRule {
            meta,
            body: Body::Effects(check),
        }
    }

    /// Pair `meta` with a query over the file's database effects and its
    /// semantic model. One registry run analyses the file once for every such
    /// rule, over the same scope analysis the scope rules read.
    pub const fn over_effects_semantic(meta: RuleMeta, check: EffectsSemFn) -> Self {
        FnRule {
            meta,
            body: Body::EffectsSemantic(check),
        }
    }

    /// Mark a rule over the database effects as one that reads their field
    /// facts, as [`over_field_effects`](Self::over_field_effects) does. A rule
    /// of another kind is returned as it is.
    pub const fn reading_fields(mut self) -> Self {
        self.body = match self.body {
            Body::Effects(check) => Body::FieldEffects(check),
            Body::EffectsSemantic(check) => Body::FieldEffectsSemantic(check),
            body => body,
        };
        self
    }

    /// Run the rule through `check`, which reads what the run shares, such
    /// as the expression index, so the rule walks nothing of its own.
    pub(crate) const fn with_shared(mut self, check: CallsFn) -> Self {
        self.body = Body::Calls(check);
        self
    }

    /// [`over_effects`](Self::over_effects) for a rule that reads the field
    /// facts of the effects. A run with no such rule enabled does not compute
    /// them.
    pub const fn over_field_effects(meta: RuleMeta, check: EffectsFn) -> Self {
        FnRule {
            meta,
            body: Body::FieldEffects(check),
        }
    }

    /// [`over_effects_semantic`](Self::over_effects_semantic) for a rule that
    /// reads the field facts of the effects.
    pub const fn over_field_effects_semantic(meta: RuleMeta, check: EffectsSemFn) -> Self {
        FnRule {
            meta,
            body: Body::FieldEffectsSemantic(check),
        }
    }

    /// Pair `meta` with a query over the file's failed finds. One registry
    /// run analyses the file once for every such rule, over the same scope
    /// analysis the scope rules read.
    pub const fn over_nulls(meta: RuleMeta, check: NullsFn) -> Self {
        FnRule {
            meta,
            body: Body::Nulls(check),
        }
    }

    /// Pair `meta` with a query over the file's local value facts. One
    /// registry run analyses the file once for every such rule, apart from
    /// the failed finds.
    pub const fn over_null_values(meta: RuleMeta, check: NullsFn) -> Self {
        FnRule {
            meta,
            body: Body::NullValues(check),
        }
    }

    /// Pair `meta` with a query over the nullable database fields the file
    /// reads. One registry run analyses the file once for every such rule,
    /// apart from the local value facts. With no schema loaded the answer is
    /// empty.
    pub const fn over_null_fields(meta: RuleMeta, check: NullsFn) -> Self {
        FnRule {
            meta,
            body: Body::NullFields(check),
        }
    }
}

impl Rule for FnRule {
    fn meta(&self) -> &RuleMeta {
        &self.meta
    }

    fn run(&self, program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
        self.run_shared(program, sem, ctx, &RunShared::default())
    }

    fn reads_handles(&self) -> bool {
        matches!(self.body, Body::Handles(_))
    }

    fn reads_fields(&self) -> bool {
        matches!(
            self.body,
            Body::FieldEffects(_) | Body::FieldEffectsSemantic(_) | Body::FieldShared(_)
        )
    }

    fn reads_scopes(&self) -> bool {
        matches!(
            self.body,
            Body::Scopes(_)
                | Body::Effects(_)
                | Body::EffectsSemantic(_)
                | Body::FieldEffects(_)
                | Body::FieldEffectsSemantic(_)
                | Body::Nulls(_)
                | Body::NullValues(_)
                | Body::NullFields(_)
                | Body::Shared(_)
                | Body::FieldShared(_)
        )
    }

    fn run_shared(
        &self,
        program: StmtList,
        sem: &Semantic,
        ctx: &AnalysisContext,
        shared: &RunShared,
    ) -> Vec<Diagnostic> {
        match self.body {
            Body::Shared(check) | Body::FieldShared(check) | Body::Flow(check) => {
                check(program, ctx, shared)
            }
            Body::Calls(check) => check(program, sem, ctx, shared),
            Body::Df(_) | Body::Project => Vec::new(),
            Body::Plain(run) => run(program, sem, ctx),
            Body::Handles(check) => check(shared.handles(program, ctx), ctx),
            Body::Scopes(check) => check(shared.scopes(program, ctx), program, ctx),
            Body::Effects(check) | Body::FieldEffects(check) => check(
                shared.effects(program, ctx),
                shared.scopes(program, ctx),
                program,
                ctx,
            ),
            Body::EffectsSemantic(check) | Body::FieldEffectsSemantic(check) => check(
                shared.effects(program, ctx),
                shared.scopes(program, ctx),
                sem,
                program,
                ctx,
            ),
            Body::Nulls(check) => check(
                shared.nulls(program, ctx),
                shared.scopes(program, ctx),
                program,
                ctx,
            ),
            Body::NullValues(check) => check(
                shared.null_values(program, ctx),
                shared.scopes(program, ctx),
                program,
                ctx,
            ),
            Body::NullFields(check) => check(
                shared.null_fields(program, ctx),
                shared.scopes(program, ctx),
                program,
                ctx,
            ),
        }
    }

    fn run_df(&self, input: &DfInput<'_>) -> Vec<Diagnostic> {
        match self.body {
            Body::Df(check) => check(input),
            _ => Vec::new(),
        }
    }
}

/// A rule group: a set of rules enabled or disabled together.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub struct RuleGroup {
    /// Dotted group name, for example `strict.calls`.
    pub name: &'static str,
    /// One-line description.
    pub description: &'static str,
    /// Whether the group's rules run when the configuration does not mention
    /// the group.
    pub enabled_by_default: bool,
    /// Whether `enable`/`disable` can switch the group. An always-on group's
    /// rules can still be turned off one by one.
    pub toggleable: bool,
}

impl RuleGroup {
    /// An opt-in group: off until enabled.
    pub const fn opt_in(name: &'static str, description: &'static str) -> Self {
        RuleGroup {
            name,
            description,
            enabled_by_default: false,
            toggleable: true,
        }
    }

    /// An always-on group.
    pub const fn always_on(name: &'static str, description: &'static str) -> Self {
        RuleGroup {
            name,
            description,
            enabled_by_default: true,
            toggleable: false,
        }
    }
}

/// The built-in groups, in documentation order.
pub const BUILTIN_GROUPS: &[RuleGroup] = &[
    RuleGroup::always_on(groups::DEFAULT, "Core correctness rules; always on."),
    RuleGroup::opt_in(
        groups::STRICT_TRANSACTIONS,
        "Implicit and over-wide transactions.",
    ),
    RuleGroup::opt_in(groups::STRICT_LOCKS, "Default and long-lived record locks."),
    RuleGroup::opt_in(
        groups::STRICT_ACCESS,
        "Per-row database access and index use.",
    ),
    RuleGroup::opt_in(groups::STRICT_HANDLES, "Leaked dynamic objects."),
    RuleGroup::opt_in(groups::STRICT_NULLS, "Unknown values reaching sinks."),
    RuleGroup::opt_in(groups::STRICT_CALLS, "Dynamic calls and shared state."),
    RuleGroup::opt_in(
        groups::STRICT_INTEGRITY,
        "Records that break mandatory fields, unique keys and validation.",
    ),
    RuleGroup::opt_in(
        groups::STRICT_PITFALLS,
        "Statements that compile and do not do what they show.",
    ),
    RuleGroup::opt_in(groups::SCHEMA, "Design rules for .df schema files."),
    RuleGroup::opt_in(groups::STYLE, "How database names are written."),
    RuleGroup::opt_in(
        groups::RENAME,
        "Calls that make the rename of a procedure or a function refuse.",
    ),
    RuleGroup::opt_in(
        groups::SECURITY,
        "What a program may do to the database and its sensitive data.",
    ),
    RuleGroup::opt_in(
        groups::RCODE,
        "Hidden files, r-code with no source and stale r-code.",
    ),
    RuleGroup::opt_in(groups::DEPRECATION, "Uses of deprecated declarations."),
];

/// The built-in rules, in run order.
pub const BUILTIN_RULES: &[FnRule] = &[
    FnRule::new(
        RuleMeta::new(
            LINT0001,
            "undefined-symbol",
            groups::DEFAULT,
            "A name that resolves to nothing in scope.",
        )
        .with_default_severity(Severity::Error),
        undefined_symbol::run,
    ),
    FnRule::new(
        RuleMeta::new(
            LINT0002,
            "unused-variable",
            groups::DEFAULT,
            "A variable or parameter that nothing references.",
        )
        .requiring_compilation_unit(),
        unused_variable::run,
    ),
    FnRule::new(
        RuleMeta::new(
            LINT0003,
            "unknown-table-or-field",
            groups::DEFAULT,
            "A field or sequence the loaded schema does not declare. A table named only in a \
             record phrase (`FOR EACH`, `FIND`, `DEFINE BUFFER ... FOR`) is not checked.",
        ),
        unknown_table_or_field::run,
    ),
    FnRule::new(
        RuleMeta::new(
            LINT0004,
            "type-mismatch-assignment",
            groups::DEFAULT,
            "An assignment whose value type does not fit the target.",
        ),
        type_mismatch_assignment::run,
    ),
    FnRule::new(
        RuleMeta::new(
            LINT0005,
            "block-var-used-outside",
            groups::DEFAULT,
            "A block-defined variable read outside its block before it is set.",
        )
        .with_default_severity(Severity::Info)
        .requiring_compilation_unit(),
        block_var_used_outside::run,
    ),
    FnRule::new(
        RuleMeta::new(
            LINT0006,
            "assigned-but-never-read",
            groups::DEFAULT,
            "A variable that is written but never read.",
        )
        .requiring_compilation_unit(),
        assigned_but_never_read::run,
    ),
    FnRule::new(
        RuleMeta::new(
            LINT0007,
            "extent-out-of-range",
            groups::DEFAULT,
            "A constant subscript of a database field that is 0, negative, above its EXTENT, or \
             on a field with no EXTENT. Needs a schema.",
        )
        .with_default_severity(Severity::Error),
        extent_out_of_range::run,
    )
    .with_shared(extent_out_of_range::check),
    FnRule::new(
        RuleMeta::new(
            LINT0008,
            "lob-field-misuse",
            groups::DEFAULT,
            "A BLOB or CLOB field used where the compiler refuses it: compared, joined, \
             assigned across types, named in a WHERE clause, or shown with DISPLAY, MESSAGE \
             or PUT. Move the data with COPY-LOB.",
        )
        .with_default_severity(Severity::Error),
        lob_field_misuse::run,
    ),
    FnRule::new(
        RuleMeta::new(
            LINT0009,
            "class-name-mismatch",
            groups::DEFAULT,
            "A CLASS, INTERFACE or ENUM name that the path of its file does not end with. The \
             compiler refuses it (12629, 12855, 17951). Needs include paths.",
        )
        .with_default_severity(Severity::Error)
        .requiring_compilation_unit(),
        class_name::mismatch,
    ),
    FnRule::new(
        RuleMeta::new(
            LINT0010,
            "class-missing-package",
            groups::DEFAULT,
            "A CLASS, INTERFACE or ENUM name with no package, in a file below a directory of an \
             include path. It compiles only with the file's own directory on the PROPATH. A class that \
             [build].entry_classes lists is not reported. Needs include paths.",
        )
        .requiring_compilation_unit(),
        class_name::missing_package,
    ),
    FnRule::new(
        RuleMeta::new(
            LINT0011,
            database_ambiguous_table::NAME,
            groups::DEFAULT,
            database_ambiguous_table::DESCRIPTION,
        )
        .with_default_severity(database_ambiguous_table::DEFAULT_SEVERITY),
        database_ambiguous_table::run,
    ),
    calls_rule(
        RuleMeta::new(
            CL001,
            run_value::NAME,
            run_value::GROUP,
            run_value::DESCRIPTION,
        )
        .with_default_severity(run_value::DEFAULT_SEVERITY),
        run_value::check,
    ),
    calls_rule(
        RuleMeta::new(
            CL002,
            dynamic_invoke::NAME,
            dynamic_invoke::GROUP,
            dynamic_invoke::DESCRIPTION,
        )
        .with_default_severity(dynamic_invoke::DEFAULT_SEVERITY),
        dynamic_invoke::check,
    ),
    FnRule {
        meta: RuleMeta::new(
            CL003,
            signature_mismatch::NAME,
            signature_mismatch::GROUP,
            signature_mismatch::DESCRIPTION,
        )
        .with_default_severity(signature_mismatch::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Calls(|program, sem, ctx, shared| {
            signature_mismatch::check(program, sem, ctx, shared)
        }),
    },
    FnRule {
        meta: RuleMeta::new(
            CL004,
            unresolved_call::NAME,
            unresolved_call::GROUP,
            unresolved_call::DESCRIPTION,
        )
        .with_default_severity(unresolved_call::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Calls(|program, _sem, ctx, shared| {
            unresolved_call::check(program, ctx, shared)
        }),
    },
    strict_rule(
        CL005,
        shared_state::NAME,
        shared_state::GROUP,
        shared_state::DESCRIPTION,
        shared_state::DEFAULT_SEVERITY,
        shared_state::run,
    )
    .with_shared(shared_state::check),
    strict_rule(
        CL006,
        member_call_mismatch::NAME,
        member_call_mismatch::GROUP,
        member_call_mismatch::DESCRIPTION,
        member_call_mismatch::DEFAULT_SEVERITY,
        member_call_mismatch::run,
    ),
    strict_rule(
        CL007,
        unknown_member::NAME,
        unknown_member::GROUP,
        unknown_member::DESCRIPTION,
        unknown_member::DEFAULT_SEVERITY,
        unknown_member::run,
    ),
    contract_rule(
        CL008,
        class_contracts::MISSING_INTERFACE_MEMBER,
        "A class that lacks a member of an interface it implements",
        class_contracts::missing_interface_member,
    ),
    contract_rule(
        CL009,
        class_contracts::MISSING_ABSTRACT_MEMBER,
        "A concrete class that lacks an ABSTRACT member of a superclass",
        class_contracts::missing_abstract_member,
    ),
    contract_rule(
        CL010,
        class_contracts::MISSING_OVERRIDE,
        "A method that overrides an inherited one without OVERRIDE",
        class_contracts::missing_override,
    ),
    contract_rule(
        CL011,
        class_contracts::OVERRIDE_WITHOUT_BASE,
        "OVERRIDE on a method that overrides nothing",
        class_contracts::override_without_base,
    ),
    FnRule {
        meta: RuleMeta::new(
            CL015,
            output_overwritten::NAME,
            output_overwritten::GROUP,
            output_overwritten::DESCRIPTION,
        )
        .with_default_severity(output_overwritten::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Calls(output_overwritten::check_shared),
    },
    calls_rule(
        RuleMeta::new(
            CL012,
            computed_event_name::NAME,
            computed_event_name::GROUP,
            computed_event_name::DESCRIPTION,
        )
        .with_default_severity(computed_event_name::DEFAULT_SEVERITY),
        computed_event_name::check,
    ),
    FnRule {
        meta: RuleMeta::new(
            CL013,
            unfollowed_handle_call::NAME,
            unfollowed_handle_call::GROUP,
            unfollowed_handle_call::DESCRIPTION,
        )
        .with_default_severity(unfollowed_handle_call::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .requiring_compilation_unit()
        .reported_at_use_site(),
        body: Body::Calls(unfollowed_handle_call::check),
    },
    calls_rule(
        RuleMeta::new(
            CL014,
            super_procedure::NAME,
            super_procedure::GROUP,
            super_procedure::DESCRIPTION,
        )
        .with_default_severity(super_procedure::DEFAULT_SEVERITY),
        super_procedure::check,
    ),
    strict_rule(
        TX006,
        missing_no_undo::NAME,
        missing_no_undo::GROUP,
        missing_no_undo::DESCRIPTION,
        missing_no_undo::DEFAULT_SEVERITY,
        missing_no_undo::run,
    ),
    handles_rule(
        HD001,
        handle_not_deleted::NAME,
        handle_not_deleted::GROUP,
        handle_not_deleted::DESCRIPTION,
        handle_not_deleted::DEFAULT_SEVERITY,
        handle_not_deleted::check,
    ),
    handles_rule(
        HD002,
        delete_not_in_finally::NAME,
        delete_not_in_finally::GROUP,
        delete_not_in_finally::DESCRIPTION,
        delete_not_in_finally::DEFAULT_SEVERITY,
        delete_not_in_finally::check,
    ),
    handles_rule(
        HD003,
        persistent_procedure_leak::NAME,
        persistent_procedure_leak::GROUP,
        persistent_procedure_leak::DESCRIPTION,
        persistent_procedure_leak::DEFAULT_SEVERITY,
        persistent_procedure_leak::check,
    ),
    handles_rule(
        HD004,
        memptr_not_freed::NAME,
        memptr_not_freed::GROUP,
        memptr_not_freed::DESCRIPTION,
        memptr_not_freed::DEFAULT_SEVERITY,
        memptr_not_freed::check,
    ),
    handles_rule(
        HD005,
        missing_widget_pool::NAME,
        missing_widget_pool::GROUP,
        missing_widget_pool::DESCRIPTION,
        missing_widget_pool::DEFAULT_SEVERITY,
        missing_widget_pool::check,
    ),
    scopes_rule(
        LK001,
        default_lock::NAME,
        default_lock::GROUP,
        default_lock::DESCRIPTION,
        default_lock::DEFAULT_SEVERITY,
        default_lock::check,
    ),
    shared_scopes_rule(
        RuleMeta::new(
            LK002,
            lock_outlives_transaction::NAME,
            lock_outlives_transaction::GROUP,
            lock_outlives_transaction::DESCRIPTION,
        )
        .with_default_severity(lock_outlives_transaction::DEFAULT_SEVERITY),
        lock_outlives_transaction::check_shared,
    ),
    shared_scopes_rule(
        RuleMeta::new(
            LK003,
            lock_upgrade_in_loop::NAME,
            lock_upgrade_in_loop::GROUP,
            lock_upgrade_in_loop::DESCRIPTION,
        )
        .with_default_severity(lock_upgrade_in_loop::DEFAULT_SEVERITY),
        lock_upgrade_in_loop::check_shared,
    ),
    FnRule {
        meta: RuleMeta::new(
            LK004,
            locked_never_true::NAME,
            locked_never_true::GROUP,
            locked_never_true::DESCRIPTION,
        )
        .with_default_severity(locked_never_true::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(locked_never_true::check_shared),
    },
    scopes_rule(
        TX001,
        implicit_transaction::NAME,
        implicit_transaction::GROUP,
        implicit_transaction::DESCRIPTION,
        implicit_transaction::DEFAULT_SEVERITY,
        implicit_transaction::check,
    ),
    scopes_rule(
        TX002,
        procedure_wide_transaction::NAME,
        procedure_wide_transaction::GROUP,
        procedure_wide_transaction::DESCRIPTION,
        procedure_wide_transaction::DEFAULT_SEVERITY,
        procedure_wide_transaction::check,
    ),
    shared_scopes_rule(
        RuleMeta::new(
            TX003,
            transaction_spans_ui::NAME,
            transaction_spans_ui::GROUP,
            transaction_spans_ui::DESCRIPTION,
        )
        .with_default_severity(transaction_spans_ui::DEFAULT_SEVERITY),
        transaction_spans_ui::check_shared,
    ),
    FnRule {
        meta: RuleMeta::new(
            TX004,
            transaction_spans_call::NAME,
            transaction_spans_call::GROUP,
            transaction_spans_call::DESCRIPTION,
        )
        .with_default_severity(transaction_spans_call::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(transaction_spans_call::check_shared),
    },
    shared_scopes_rule(
        RuleMeta::new(
            TX005,
            scope_widened::NAME,
            scope_widened::GROUP,
            scope_widened::DESCRIPTION,
        )
        .with_default_severity(scope_widened::DEFAULT_SEVERITY),
        scope_widened::check_shared,
    ),
    effects_rule(
        DB001,
        find_in_loop::NAME,
        find_in_loop::GROUP,
        find_in_loop::DESCRIPTION,
        find_in_loop::DEFAULT_SEVERITY,
        find_in_loop::check,
    ),
    effects_rule(
        DB002,
        whole_index_scan::NAME,
        whole_index_scan::GROUP,
        whole_index_scan::DESCRIPTION,
        whole_index_scan::DEFAULT_SEVERITY,
        whole_index_scan::check,
    ),
    effects_rule(
        DB005,
        find_not_unique::NAME,
        find_not_unique::GROUP,
        find_not_unique::DESCRIPTION,
        find_not_unique::DEFAULT_SEVERITY,
        find_not_unique::check,
    ),
    effects_rule(
        DB006,
        unknown_use_index::NAME,
        unknown_use_index::GROUP,
        unknown_use_index::DESCRIPTION,
        unknown_use_index::DEFAULT_SEVERITY,
        unknown_use_index::check,
    ),
    FnRule {
        meta: RuleMeta::new(
            DB007,
            break_group_skipped::NAME,
            break_group_skipped::GROUP,
            break_group_skipped::DESCRIPTION,
        )
        .with_default_severity(break_group_skipped::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(break_group_skipped::check_shared),
    },
    FnRule {
        meta: RuleMeta::new(
            DB008,
            class_buffer_moved::NAME,
            class_buffer_moved::GROUP,
            class_buffer_moved::DESCRIPTION,
        )
        .with_default_severity(class_buffer_moved::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(class_buffer_moved::check_shared),
    },
    FnRule {
        meta: RuleMeta::new(
            DB009,
            class_buffer_unpositioned::NAME,
            class_buffer_unpositioned::GROUP,
            class_buffer_unpositioned::DESCRIPTION,
        )
        .with_default_severity(class_buffer_unpositioned::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(class_buffer_unpositioned::check_shared),
    },
    FnRule {
        meta: RuleMeta::new(
            DB010,
            condition_false::NAME,
            condition_false::GROUP,
            condition_false::DESCRIPTION,
        )
        .with_default_severity(condition_false::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(condition_false::check_shared),
    },
    FnRule {
        meta: RuleMeta::new(
            DB011,
            first_with_by::NAME,
            first_with_by::GROUP,
            first_with_by::DESCRIPTION,
        )
        .with_default_severity(first_with_by::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(first_with_by::check_shared),
    },
    FnRule {
        meta: RuleMeta::new(
            DB012,
            walked_index_changed::NAME,
            walked_index_changed::GROUP,
            walked_index_changed::DESCRIPTION,
        )
        .with_default_severity(walked_index_changed::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(walked_index_changed::check_shared),
    },
    FnRule {
        meta: RuleMeta::new(
            DB013,
            where_fails_early::NAME,
            where_fails_early::GROUP,
            where_fails_early::DESCRIPTION,
        )
        .with_default_severity(where_fails_early::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Calls(where_fails_early::check),
    },
    FnRule {
        meta: RuleMeta::new(
            DB014,
            preselect_never_ends::NAME,
            preselect_never_ends::GROUP,
            preselect_never_ends::DESCRIPTION,
        )
        .with_default_severity(preselect_never_ends::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Calls(|program, _sem, ctx, shared| {
            preselect_never_ends::check_shared(program, ctx, shared)
        }),
    },
    FnRule::new(
        RuleMeta::new(
            DB015,
            descending_inherited::NAME,
            descending_inherited::GROUP,
            descending_inherited::DESCRIPTION,
        )
        .with_default_severity(descending_inherited::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        descending_inherited::run,
    )
    .with_shared(descending_inherited::check),
    FnRule {
        meta: RuleMeta::new(
            DB016,
            for_without_each::NAME,
            for_without_each::GROUP,
            for_without_each::DESCRIPTION,
        )
        .with_default_severity(for_without_each::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(for_without_each::check_shared),
    },
    FnRule {
        meta: RuleMeta::new(
            DB017,
            not_on_indexed_logical::NAME,
            not_on_indexed_logical::GROUP,
            not_on_indexed_logical::DESCRIPTION,
        )
        .with_default_severity(not_on_indexed_logical::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(not_on_indexed_logical::check_shared),
    },
    FnRule::over_null_values(
        RuleMeta::new(
            NL001,
            unknown_in_comparison::NAME,
            unknown_in_comparison::GROUP,
            unknown_in_comparison::DESCRIPTION,
        )
        .with_default_severity(unknown_in_comparison::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        unknown_in_comparison::check,
    ),
    FnRule::over_null_values(
        RuleMeta::new(
            NL002,
            unknown_propagation::NAME,
            unknown_propagation::GROUP,
            unknown_propagation::DESCRIPTION,
        )
        .with_default_severity(unknown_propagation::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        unknown_propagation::check,
    ),
    FnRule::over_nulls(
        RuleMeta::new(
            NL003,
            field_after_failed_find::NAME,
            field_after_failed_find::GROUP,
            field_after_failed_find::DESCRIPTION,
        )
        .with_default_severity(field_after_failed_find::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        field_after_failed_find::check,
    ),
    FnRule::over_null_fields(
        RuleMeta::new(
            NL004,
            nullable_db_field::NAME,
            nullable_db_field::GROUP,
            nullable_db_field::DESCRIPTION,
        )
        .with_default_severity(nullable_db_field::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        nullable_db_field::check,
    ),
    FnRule {
        meta: RuleMeta::new(
            NL005,
            missing_return::NAME,
            missing_return::GROUP,
            missing_return::DESCRIPTION,
        )
        .with_default_severity(missing_return::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Flow(missing_return::check),
    },
    effects_rule(
        IG001,
        create_misses_mandatory::NAME,
        create_misses_mandatory::GROUP,
        create_misses_mandatory::DESCRIPTION,
        create_misses_mandatory::DEFAULT_SEVERITY,
        create_misses_mandatory::check,
    )
    .reading_fields(),
    effects_rule(
        IG002,
        create_misses_unique_key::NAME,
        create_misses_unique_key::GROUP,
        create_misses_unique_key::DESCRIPTION,
        create_misses_unique_key::DEFAULT_SEVERITY,
        create_misses_unique_key::check,
    )
    .reading_fields(),
    effects_rule(
        IG003,
        valexp_bypassed::NAME,
        valexp_bypassed::GROUP,
        valexp_bypassed::DESCRIPTION,
        valexp_bypassed::DEFAULT_SEVERITY,
        valexp_bypassed::check,
    )
    .reading_fields(),
    FnRule::over_field_effects_semantic(
        RuleMeta::new(
            ST001,
            abbreviated_schema_name::NAME,
            abbreviated_schema_name::GROUP,
            abbreviated_schema_name::DESCRIPTION,
        )
        .with_default_severity(abbreviated_schema_name::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        abbreviated_schema_name::check,
    ),
    FnRule::new(
        RuleMeta::new(
            ABLSEC017,
            triggers_disabled::NAME,
            triggers_disabled::GROUP,
            triggers_disabled::DESCRIPTION,
        )
        .with_default_severity(triggers_disabled::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .with_help(triggers_disabled::HELP)
        .with_security_severity(SecuritySeverity::Medium)
        .context_free()
        .reported_at_use_site(),
        triggers_disabled::check,
    ),
    FnRule::over_effects(
        RuleMeta::new(
            ABLSEC018,
            metaschema_write::NAME,
            metaschema_write::GROUP,
            metaschema_write::DESCRIPTION,
        )
        .with_default_severity(metaschema_write::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .with_help(metaschema_write::HELP)
        .with_security_severity(SecuritySeverity::Medium)
        .context_free()
        .reported_at_use_site(),
        metaschema_write::check,
    ),
    FnRule::over_effects(
        RuleMeta::new(
            ABLSEC019,
            table_write_policy::NAME,
            table_write_policy::GROUP,
            table_write_policy::DESCRIPTION,
        )
        .with_default_severity(table_write_policy::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .with_help(table_write_policy::HELP)
        .with_security_severity(SecuritySeverity::Medium)
        .context_free()
        .reported_at_use_site(),
        table_write_policy::check,
    ),
    FnRule {
        meta: RuleMeta::new(
            ABLSEC020,
            sensitive_field_logged::NAME,
            sensitive_field_logged::GROUP,
            sensitive_field_logged::DESCRIPTION,
        )
        .with_default_severity(sensitive_field_logged::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .with_help(sensitive_field_logged::HELP)
        .with_security_severity(SecuritySeverity::Medium)
        .context_free()
        .reported_at_use_site(),
        body: Body::FieldShared(sensitive_field_logged::check_shared),
    },
    FnRule {
        meta: RuleMeta::new(
            ABLSEC021,
            sensitive_field_serialized::NAME,
            sensitive_field_serialized::GROUP,
            sensitive_field_serialized::DESCRIPTION,
        )
        .with_default_severity(sensitive_field_serialized::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .with_help(sensitive_field_serialized::HELP)
        .with_security_severity(SecuritySeverity::Medium)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(sensitive_field_serialized::check_shared),
    },
    FnRule {
        meta: RuleMeta::new(
            ABLSEC022,
            credential_stored_plain::NAME,
            credential_stored_plain::GROUP,
            credential_stored_plain::DESCRIPTION,
        )
        .with_default_severity(credential_stored_plain::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .with_help(credential_stored_plain::HELP)
        .with_security_severity(SecuritySeverity::High)
        .context_free()
        .reported_at_use_site(),
        body: Body::FieldShared(credential_stored_plain::check_shared),
    },
    strict_rule(
        PF001,
        assign_when_order::NAME,
        assign_when_order::GROUP,
        assign_when_order::DESCRIPTION,
        assign_when_order::DEFAULT_SEVERITY,
        assign_when_order::run,
    )
    .with_shared(assign_when_order::check),
    strict_rule(
        PF002,
        json_write_output::NAME,
        json_write_output::GROUP,
        json_write_output::DESCRIPTION,
        json_write_output::DEFAULT_SEVERITY,
        json_write_output::run,
    )
    .with_shared(json_write_output::check),
    strict_rule(
        PF003,
        empty_then::NAME,
        empty_then::GROUP,
        empty_then::DESCRIPTION,
        empty_then::DEFAULT_SEVERITY,
        empty_then::run,
    )
    .with_shared(empty_then::check),
    strict_rule(
        PF004,
        run_surplus_parenthesis::NAME,
        run_surplus_parenthesis::GROUP,
        run_surplus_parenthesis::DESCRIPTION,
        run_surplus_parenthesis::DEFAULT_SEVERITY,
        run_surplus_parenthesis::run,
    )
    .with_shared(run_surplus_parenthesis::check),
    strict_rule(
        PF005,
        app_error_without_number::NAME,
        app_error_without_number::GROUP,
        app_error_without_number::DESCRIPTION,
        app_error_without_number::DEFAULT_SEVERITY,
        app_error_without_number::run,
    )
    .with_shared(app_error_without_number::check),
    strict_rule(
        PF006,
        buffer_compare_mode::NAME,
        buffer_compare_mode::GROUP,
        buffer_compare_mode::DESCRIPTION,
        buffer_compare_mode::DEFAULT_SEVERITY,
        buffer_compare_mode::run,
    )
    .with_shared(buffer_compare_mode::check),
    strict_rule(
        PF007,
        set_parameter_output::NAME,
        set_parameter_output::GROUP,
        set_parameter_output::DESCRIPTION,
        set_parameter_output::DEFAULT_SEVERITY,
        set_parameter_output::run,
    )
    .with_shared(set_parameter_output::check),
    strict_rule(
        PF008,
        find_next_not_caught::NAME,
        find_next_not_caught::GROUP,
        find_next_not_caught::DESCRIPTION,
        find_next_not_caught::DEFAULT_SEVERITY,
        find_next_not_caught::run,
    ),
    strict_rule(
        PF009,
        import_dynamic_extent::NAME,
        import_dynamic_extent::GROUP,
        import_dynamic_extent::DESCRIPTION,
        import_dynamic_extent::DEFAULT_SEVERITY,
        import_dynamic_extent::run,
    )
    .with_shared(import_dynamic_extent::check),
    strict_rule(
        PF010,
        time_format_decimal::NAME,
        time_format_decimal::GROUP,
        time_format_decimal::DESCRIPTION,
        time_format_decimal::DEFAULT_SEVERITY,
        time_format_decimal::run,
    )
    .with_shared(time_format_decimal::check),
    FnRule {
        meta: RuleMeta::new(
            HD006,
            memptr_not_resized::NAME,
            memptr_not_resized::GROUP,
            memptr_not_resized::DESCRIPTION,
        )
        .with_default_severity(memptr_not_resized::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(memptr_not_resized::check_shared),
    },
    FnRule {
        meta: RuleMeta::new(
            DP001,
            deprecated_use::NAME,
            deprecated_use::GROUP,
            deprecated_use::DESCRIPTION,
        )
        .with_default_severity(deprecated_use::DEFAULT_SEVERITY)
        .with_stability(Stability::Preview)
        .context_free()
        .reported_at_use_site(),
        body: Body::Shared(deprecated_use::check),
    },
];

/// A syntactic strict rule: context-free, and in preview until its
/// false-positive rate on a real corpus is measured.
const fn strict_rule(
    code: &'static str,
    name: &'static str,
    group: &'static str,
    description: &'static str,
    severity: Severity,
    run: RuleFn,
) -> FnRule {
    FnRule::new(
        RuleMeta::new(code, name, group, description)
            .with_default_severity(severity)
            .with_stability(Stability::Preview)
            .context_free(),
        run,
    )
}

/// A rule over the contracts of a class with its supertypes: in preview, like
/// [`strict_rule`]. The class that a finding names can get its members from an
/// include, so the finding is reported where the includer sees it.
const fn contract_rule(
    code: &'static str,
    name: &'static str,
    description: &'static str,
    check: fn(StmtList, &AnalysisContext, &RunShared) -> Vec<Diagnostic>,
) -> FnRule {
    FnRule {
        meta: RuleMeta::new(code, name, class_contracts::GROUP, description)
            .with_default_severity(class_contracts::DEFAULT_SEVERITY)
            .with_stability(Stability::Preview)
            .context_free()
            .reported_at_use_site(),
        body: Body::Flow(check),
    }
}

/// A strict rule over the calls of a file, context-free and in preview like
/// [`strict_rule`].
const fn calls_rule(meta: RuleMeta, check: CallsFn) -> FnRule {
    FnRule {
        meta: meta.with_stability(Stability::Preview).context_free(),
        body: Body::Calls(check),
    }
}

/// A strict rule over the lifetimes of dynamic objects: context-free and in
/// preview, like [`strict_rule`].
const fn handles_rule(
    code: &'static str,
    name: &'static str,
    group: &'static str,
    description: &'static str,
    severity: Severity,
    check: HandlesFn,
) -> FnRule {
    FnRule::over_handles(
        RuleMeta::new(code, name, group, description)
            .with_default_severity(severity)
            .with_stability(Stability::Preview)
            .context_free()
            .reported_at_use_site(),
        check,
    )
}

/// A strict rule over buffer scopes, transactions and locks: routed like
/// [`handles_rule`], because its answer can depend on the includer.
const fn scopes_rule(
    code: &'static str,
    name: &'static str,
    group: &'static str,
    description: &'static str,
    severity: Severity,
    check: ScopesFn,
) -> FnRule {
    FnRule::over_scopes(
        RuleMeta::new(code, name, group, description)
            .with_default_severity(severity)
            .with_stability(Stability::Preview)
            .context_free()
            .reported_at_use_site(),
        check,
    )
}

/// [`scopes_rule`] for a rule that reads other shared facts beside the scopes.
const fn shared_scopes_rule(
    meta: RuleMeta,
    check: fn(StmtList, &AnalysisContext, &RunShared) -> Vec<Diagnostic>,
) -> FnRule {
    FnRule {
        meta: meta
            .with_stability(Stability::Preview)
            .context_free()
            .reported_at_use_site(),
        body: Body::Shared(check),
    }
}

/// A strict rule over database effects: routed like [`scopes_rule`].
const fn effects_rule(
    code: &'static str,
    name: &'static str,
    group: &'static str,
    description: &'static str,
    severity: Severity,
    check: EffectsFn,
) -> FnRule {
    FnRule::over_effects(
        RuleMeta::new(code, name, group, description)
            .with_default_severity(severity)
            .with_stability(Stability::Preview)
            .context_free()
            .reported_at_use_site(),
        check,
    )
}

/// Why a rule or group could not be registered.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum RegistryError {
    /// The code or name is already taken by another rule.
    DuplicateRule(String),
    /// The group name is already registered.
    DuplicateGroup(String),
    /// The rule names a group that is not registered.
    UnknownGroup {
        /// The rule's code.
        rule: String,
        /// The group it names.
        group: String,
    },
}

impl fmt::Display for RegistryError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            RegistryError::DuplicateRule(s) => write!(f, "rule `{s}` is already registered"),
            RegistryError::DuplicateGroup(s) => write!(f, "group `{s}` is already registered"),
            RegistryError::UnknownGroup { rule, group } => {
                write!(f, "rule `{rule}` names unregistered group `{group}`")
            }
        }
    }
}

impl std::error::Error for RegistryError {}

/// A set of rules and groups, and the dispatcher that runs them.
///
/// [`Registry::builtin`] holds every built-in rule; [`register`](Self::register)
/// adds a consumer rule beside them. Codes and names are unique across the
/// registry, compared case-insensitively.
pub struct Registry {
    groups: Vec<RuleGroup>,
    rules: Vec<Box<dyn Rule>>,
}

impl fmt::Debug for Registry {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Registry")
            .field("groups", &self.groups)
            .field(
                "rules",
                &self.rules.iter().map(|r| r.meta().code).collect::<Vec<_>>(),
            )
            .finish()
    }
}

/// The rule as the severity map names it, with its group already found.
fn rule_ref_in<'a>(meta: &'a RuleMeta, group: Option<&'a RuleGroup>) -> LintRuleRef<'a> {
    LintRuleRef {
        code: meta.code,
        name: meta.name,
        group: group.filter(|g| g.toggleable).map(|g| g.name),
        enabled_by_default: group.is_none_or(|g| g.enabled_by_default),
        default_severity: meta.default_severity,
    }
}

impl Registry {
    /// The built-in groups and no rules.
    pub fn empty() -> Self {
        Registry {
            groups: BUILTIN_GROUPS.to_vec(),
            rules: Vec::new(),
        }
    }

    /// Every built-in group and rule.
    pub fn builtin() -> Self {
        let mut registry = Self::empty();
        let others = crate::df::rules().chain(crate::rcode::rules());
        for rule in BUILTIN_RULES.iter().chain(others) {
            registry
                .register(*rule)
                .expect("built-in rules are unique and name built-in groups");
        }
        registry
    }

    /// A shared [`Registry::builtin`], built once per process.
    pub fn builtin_shared() -> &'static Registry {
        static BUILTIN: OnceLock<Registry> = OnceLock::new();
        BUILTIN.get_or_init(Registry::builtin)
    }

    /// Add a group.
    pub fn register_group(&mut self, group: RuleGroup) -> Result<(), RegistryError> {
        if self.group(group.name).is_some() {
            return Err(RegistryError::DuplicateGroup(group.name.to_string()));
        }
        self.groups.push(group);
        Ok(())
    }

    /// Add a rule. It runs after every rule registered before it.
    pub fn register(&mut self, rule: impl Rule + 'static) -> Result<(), RegistryError> {
        self.register_boxed(Box::new(rule))
    }

    /// Add an already-boxed rule.
    pub fn register_boxed(&mut self, rule: Box<dyn Rule>) -> Result<(), RegistryError> {
        let meta = *rule.meta();
        for selector in [meta.code, meta.name] {
            if self.rule(selector).is_some() {
                return Err(RegistryError::DuplicateRule(selector.to_string()));
            }
        }
        if self.group(meta.group).is_none() {
            return Err(RegistryError::UnknownGroup {
                rule: meta.code.to_string(),
                group: meta.group.to_string(),
            });
        }
        self.rules.push(rule);
        Ok(())
    }

    /// Every rule, in run order.
    pub fn rules(&self) -> impl Iterator<Item = &dyn Rule> {
        self.rules.iter().map(|r| &**r)
    }

    /// Every group, built-in first.
    pub fn groups(&self) -> &[RuleGroup] {
        &self.groups
    }

    /// The rule with this code or name, compared case-insensitively.
    pub fn rule(&self, selector: &str) -> Option<&dyn Rule> {
        let selector = selector.trim();
        self.rules().find(|r| {
            r.meta().code.eq_ignore_ascii_case(selector)
                || r.meta().name.eq_ignore_ascii_case(selector)
        })
    }

    /// The group with this exact name, compared case-insensitively.
    pub fn group(&self, name: &str) -> Option<&RuleGroup> {
        // A rule names its group with the group's own constant, so the exact
        // match is the usual hit. It stands for the slow scan only for a name
        // with no blanks at its ends: the scan trims the name and never the
        // group's, so a group registered as `"acme "` is not found by the
        // name `"acme "`.
        if name == name.trim()
            && let Some(group) = self.groups.iter().find(|g| g.name == name)
        {
            return Some(group);
        }
        self.groups
            .iter()
            .find(|g| g.name.eq_ignore_ascii_case(name.trim()))
    }

    /// The groups a configuration selector names: the group itself, or every
    /// group under a dotted prefix (`strict` names every `strict.*` group).
    pub fn groups_selected_by(&self, selector: &str) -> Vec<&RuleGroup> {
        let selector = selector.trim().to_ascii_lowercase();
        self.groups
            .iter()
            .filter(|g| {
                let name = g.name.to_ascii_lowercase();
                name == selector
                    || name
                        .strip_prefix(&selector)
                        .is_some_and(|rest| rest.starts_with('.'))
            })
            .collect()
    }

    /// The severity `rule` reports at under `map`, or `None` when it is off.
    pub fn severity_for(&self, rule: &dyn Rule, map: &LintSeverityMap) -> Option<Severity> {
        map.severity_for(&self.rule_ref(rule))
    }

    /// Whether `map` can turn `rule` on for some file, so that a caller can
    /// skip the work of a rule that is off for every one.
    pub fn may_enable(&self, rule: &dyn Rule, map: &LintSeverityMap) -> bool {
        map.may_enable(&self.rule_ref(rule))
    }

    fn rule_ref<'a>(&'a self, rule: &'a dyn Rule) -> LintRuleRef<'a> {
        let meta = rule.meta();
        rule_ref_in(meta, self.group(meta.group))
    }

    /// Run every rule that `ctx.lint_severities` enables, in run order.
    pub fn run(&self, program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
        self.run_where(program, sem, ctx, |_| true)
    }

    /// Run the rules that both `select` accepts and `ctx.lint_severities`
    /// enables, in run order.
    ///
    /// Each rule's diagnostics are remapped to its resolved severity. A rule
    /// that needs the whole compilation unit is skipped on an include fragment.
    pub fn run_where(
        &self,
        program: StmtList,
        sem: &Semantic,
        ctx: &AnalysisContext,
        select: impl Fn(&RuleMeta) -> bool,
    ) -> Vec<Diagnostic> {
        self.run_where_shared(program, sem, ctx, select, &RunShared::default())
    }

    /// Run selected rules with caller-supplied lazy facts.
    pub fn run_where_shared(
        &self,
        program: StmtList,
        sem: &Semantic,
        ctx: &AnalysisContext,
        select: impl Fn(&RuleMeta) -> bool,
        shared: &RunShared,
    ) -> Vec<Diagnostic> {
        let fragment = ctx.source_context.is_include_fragment();
        // Resolve each rule's severity once: the two look-aheads below and the
        // run loop all read it, and a lookup walks the severity layers.
        // The rules of a group stand together, so a group is looked up once for
        // a run of them.
        let mut last: Option<(&str, Option<&RuleGroup>)> = None;
        let severities: Vec<Option<Severity>> = self
            .rules()
            .map(|rule| {
                let meta = rule.meta();
                if meta.target != RuleTarget::Abl
                    || !select(meta)
                    || (fragment && meta.requires_compilation_unit)
                {
                    return None;
                }
                let group = match last {
                    Some((name, group)) if std::ptr::eq(name, meta.group) => group,
                    _ => self.group(meta.group),
                };
                last = Some((meta.group, group));
                ctx.lint_severities.severity_for(&rule_ref_in(meta, group))
            })
            .collect();
        shared.fields_read(
            self.rules()
                .zip(&severities)
                .any(|(r, sev)| sev.is_some() && r.reads_fields()),
        );
        let mut decided = false;
        let mut out = Vec::new();
        for (i, (rule, severity)) in self.rules().zip(&severities).enumerate() {
            let Some(severity) = *severity else {
                continue;
            };
            ctx.index.checkpoint();
            // The first rule over the dynamic objects asks whether the
            // scopes will be analysed too.
            if !decided && rule.reads_handles() {
                decided = true;
                let scopes = self
                    .rules()
                    .zip(&severities)
                    .skip(i + 1)
                    .any(|(r, sev)| sev.is_some() && r.reads_scopes());
                shared.share_flow(scopes);
            }
            out.extend(
                rule.run_shared(program, sem, ctx, shared)
                    .into_iter()
                    .map(|mut d| {
                        d.severity = severity;
                        d
                    }),
            );
        }
        out
    }

    /// Run every `.df` rule that `severities` enables over `input`, in
    /// registration order. Each diagnostic is reported at its rule's resolved
    /// severity. A rule over ABL files is not run.
    pub fn run_df(&self, input: &DfInput<'_>, severities: &LintSeverityMap) -> Vec<Diagnostic> {
        let mut out = Vec::new();
        for rule in self.rules() {
            if rule.meta().target != RuleTarget::Df {
                continue;
            }
            let Some(severity) = self.severity_for(rule, severities) else {
                continue;
            };
            out.extend(rule.run_df(input).into_iter().map(|mut d| {
                d.severity = severity;
                d
            }));
        }
        out
    }
}
