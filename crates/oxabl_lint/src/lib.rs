//! Lint rules for Progress ABL, driven by the [`oxabl_semantic::Semantic`]
//! side-table model.
//!
//! Each rule is implemented as a standalone function that walks the program +
//! semantic result and returns a `Vec<Diagnostic>`:
//!
//! | Code     | Name                       | Default  | What it fires on                                        |
//! |----------|----------------------------|----------|--------------------------------------------------------|
//! | LINT0001 | `undefined-symbol`         | Error    | [`Resolution::Unresolved { reason: NotInScope }`]      |
//! | LINT0002 | `unused-variable`          | Warning  | Variables / Parameters never referenced at all (a variable has a removal fix) |
//! | LINT0003 | `unknown-table-or-field`   | Warning  | Field / sequence references under `schema_loaded`      |
//! | LINT0004 | `type-mismatch-assignment` | Warning  | Assignment type mismatches / narrowing conversions     |
//! | LINT0005 | `block-var-used-outside`   | Info     | Block-defined variable read outside its block, unset   |
//! | LINT0006 | `assigned-but-never-read`  | Warning  | Dead store: written, never read; at the write site      |
//! | LINT0007 | `extent-out-of-range`      | Error    | Constant subscript of a database field outside its EXTENT |
//! | LINT0008 | `lob-field-misuse`         | Error    | BLOB or CLOB field used where the compiler refuses it   |
//! | LINT0009 | `class-name-mismatch`      | Error    | A `CLASS` name that the path of its file does not end with |
//! | LINT0010 | `class-missing-package`    | Warning  | A `CLASS` name with no package in a file in a subdirectory |
//! | LINT0011 | `database-ambiguous-table` | Error    | A table or sequence name that two databases hold        |
//!
//! LINT0002 and LINT0006 divide one population — symbols nothing reads — by
//! whether anything ever wrote to them, so a symbol yields exactly one
//! diagnostic. A project that had silenced `unused-variable` therefore needs to
//! silence `assigned-but-never-read` as well to keep the write-only half quiet.
//!
//! Both stay silent for a name that an `&IF` branch the preprocessor did not
//! take holds: another compile of the file (another includer, another `OPSYS`,
//! a defined name) can take that branch and read the variable. The rule marks
//! the finding (`Diagnostic::unless_skipped_text_holds`), and the collector,
//! which has the skipped text, drops it.
//!
//! # Registry, groups and configuration
//!
//! Every rule is registered in a [`Registry`] with its [`RuleMeta`]: code,
//! kebab name, group, description, default severity and stability.
//! [`Registry::builtin`] holds the rules above; a consumer adds its own with
//! [`Registry::register`] and runs a subset with [`Registry::run_where`].
//! [`lint_file`] runs the built-in registry.
//!
//! The rules above are in the always-on `default` group. The `strict.*`,
//! `schema`, `style` and `security` groups ([`BUILTIN_GROUPS`]) are opt-in. Which rules run, and at what
//! severity, comes from [`AnalysisContext::lint_severities`], which
//! `[workspace.lint]` in `oxabl.toml` configures globally and per directory.
//! The per-rule function signatures do not change.
//!
//! The syntactic strict rules below are registered in [`Registry::builtin`]
//! in their opt-in groups, so [`lint_file`] runs them only where the
//! configuration enables the group or the rule. They are in preview and
//! context-free ([`RuleMeta::context_free`]); each module carries its rule's
//! documentation and its metadata constants (`NAME`, `GROUP`,
//! `DEFAULT_SEVERITY`, `DESCRIPTION`):
//!
//! | Code  | Module                      | Group                 | What it fires on                                          |
//! |-------|-----------------------------|-----------------------|-----------------------------------------------------------|
//! | CL001 | [`run_value`]               | `strict.calls`        | `RUN VALUE(...)`                                          |
//! | CL002 | [`dynamic_invoke`]          | `strict.calls`        | `DYNAMIC-FUNCTION`, `DYNAMIC-INVOKE`, `DYNAMIC-NEW`, `DYNAMIC-PROPERTY`, `CREATE CALL` |
//! | CL003 | [`signature_mismatch`]      | `strict.calls`        | a static `RUN` whose arguments differ from the callee's parameters in count, kind, mode or type |
//! | CL004 | [`unresolved_call`]         | `strict.calls`        | a static `RUN` of a name that is neither a procedure of the file nor a program on the search paths |
//! | CL005 | [`shared_state`]            | `strict.calls`        | `NEW SHARED`, `NEW GLOBAL SHARED` and `SHARED` definitions |
//! | CL006 | [`member_call_mismatch`]    | `strict.calls`        | a call of a built-in method, or a `NEW` of a built-in class, that no overload takes |
//! | CL007 | [`unknown_member`]          | `strict.calls`        | a member name that the type of the receiver does not have |
//! | CL008 | [`class_contracts`]         | `strict.calls`        | a class that lacks a member of an interface it implements |
//! | CL009 | [`class_contracts`]         | `strict.calls`        | a concrete class that lacks an `ABSTRACT` member of a superclass |
//! | CL010 | [`class_contracts`]         | `strict.calls`        | a method that overrides an inherited one without `OVERRIDE` |
//! | CL011 | [`class_contracts`]         | `strict.calls`        | `OVERRIDE` on a method that overrides nothing |
//! | CL015 | [`output_overwritten`]        | `strict.calls`        | an `OUTPUT` argument overwritten on every path before it is read |
//! | CL012 | [`computed_event_name`]     | `rename`              | an event statement or a callback with a computed procedure name |
//! | CL013 | [`unfollowed_handle_call`]  | `rename`              | a call through a handle that is not followed, `RUN SUPER` |
//! | CL014 | [`super_procedure`]         | `rename`              | `ADD-SUPER-PROCEDURE` |
//! | TX006 | [`missing_no_undo`]         | `strict.transactions` | variable, parameter, temp-table or property without `NO-UNDO` |
//! | HD001 | [`handle_not_deleted`]      | `strict.handles`      | a dynamic object that some path loses without a delete    |
//! | HD002 | [`delete_not_in_finally`]   | `strict.handles`      | a delete that an error before it skips                    |
//! | HD003 | [`persistent_procedure_leak`] | `strict.handles`    | `RUN ... PERSISTENT SET h` that nothing deletes           |
//! | HD004 | [`memptr_not_freed`]        | `strict.handles`      | `SET-SIZE(m) = n` with no `SET-SIZE(m) = 0`               |
//! | HD005 | [`missing_widget_pool`]     | `strict.handles`      | dynamic objects with no widget pool scoped to the procedure |
//! | HD006 | [`memptr_not_resized`]      | `strict.handles`      | `SET-SIZE(m) = n` on a MEMPTR that every path reaches already sized, which does nothing |
//! | LK001 | [`default_lock`]            | `strict.locks`        | a database read with no lock phrase (`SHARE-LOCK`)        |
//! | LK002 | [`lock_outlives_transaction`] | `strict.locks`      | a record still locked after its transaction, because the buffer scope is wider |
//! | LK003 | [`lock_upgrade_in_loop`]    | `strict.locks`        | a `NO-LOCK` read upgraded to `EXCLUSIVE-LOCK` on every iteration |
//! | LK004 | [`locked_never_true`]       | `strict.locks`        | a `LOCKED` test after a `FIND` without `NO-WAIT` |
//! | TX001 | [`implicit_transaction`]    | `strict.transactions` | a block that is a transaction only because it updates the database |
//! | TX002 | [`procedure_wide_transaction`] | `strict.transactions` | a main block that is a transaction block                |
//! | TX003 | [`transaction_spans_ui`]    | `strict.transactions` | a statement that waits for the user inside a transaction  |
//! | TX004 | [`transaction_spans_call`]  | `strict.transactions` | a `RUN` inside a transaction whose callee is not in the file |
//! | TX005 | [`scope_widened`]           | `strict.transactions` | a reference that raises a `FOR` block's buffer scope to the procedure |
//! | DB001 | [`find_in_loop`]            | `strict.access`       | a `FIND` or `CAN-FIND` that runs once per row of a record or counted loop (N+1) |
//! | DB002 | [`whole_index_scan`]        | `strict.access`       | a search with a condition that brackets no index, so it reads the whole index |
//! | DB005 | [`find_not_unique`]         | `strict.access`       | a `FIND` with no `FIRST` or `LAST` that does not match a unique index in full |
//! | DB006 | [`unknown_use_index`]       | `strict.access`       | a `USE-INDEX` that names no index of the table, or an inactive index |
//! | DB007 | [`break_group_skipped`]     | `strict.access`       | a `FIRST-OF` or `LAST-OF` that a condition on the row can skip |
//! | DB008 | [`class_buffer_moved`]      | `strict.access`       | a class default buffer used after a method that positions it |
//! | DB009 | [`class_buffer_unpositioned`] | `strict.access`     | a class default buffer read before the method positions it |
//! | DB010 | [`condition_false`]           | `strict.access`     | a condition that is never true: `AVAILABLE` after `RELEASE`, or a literal `FALSE` |
//! | DB011 | [`first_with_by`]             | `strict.access`     | a `FOR FIRST` or `FOR LAST` with a `BY` that its index does not give: the `BY` sorts nothing |
//! | DB012 | [`walked_index_changed`]      | `strict.access`     | a `FOR EACH` that assigns a field of the index it walks, so a record can be read again |
//! | DB013 | [`where_fails_early`]         | `strict.access`     | a `WHERE` call that can raise, behind a test of its variable that cannot guard it: the term is computed before the search |
//! | DB014 | [`preselect_never_ends`]      | `strict.access`     | a `REPEAT` over a `PRESELECT` with `FIND NEXT ... NO-ERROR` and no way out: it never reaches the end of the list |
//! | DB015 | [`descending_inherited`]      | `strict.access`     | a temp-table index component with no direction after a `DESCENDING` one: it is descending too (it has a fix) |
//! | DB016 | [`for_without_each`]          | `strict.access`     | a `FOR` with a `WHERE` and no `EACH`, `FIRST` or `LAST` whose condition does not match a unique index in full |
//! | DB017 | [`not_on_indexed_logical`]    | `strict.access`     | `NOT f` or `f <> YES` on a logical field that an index starts with: a negation brackets no index, `f = NO` does |
//! | NL001 | [`unknown_in_comparison`]   | `strict.nulls`        | a local that may hold `?` in an ordering comparison or as a condition |
//! | NL002 | [`unknown_propagation`]     | `strict.nulls`        | a local that may hold `?` in arithmetic whose result is stored or displayed |
//! | NL003 | [`field_after_failed_find`] | `strict.nulls`        | a buffer field used after a `FIND ... NO-ERROR` that may have failed |
//! | NL004 | [`nullable_db_field`]       | `strict.nulls`        | a database field that starts at `?` and is not mandatory, in a comparison or arithmetic |
//! | NL005 | [`missing_return`]          | `strict.nulls`        | a method, function or property getter with a return type that can end without `RETURN`, or `RETURN` with no value |
//! | IG001 | [`create_misses_mandatory`] | `strict.integrity`    | a `CREATE` that leaves a mandatory field at its unknown initial value (error 110) |
//! | IG002 | [`create_misses_unique_key`] | `strict.integrity`   | a `CREATE` that leaves every field of a unique index at its initial value (error 132 at the second record) |
//! | IG003 | [`valexp_bypassed`]         | `strict.integrity`    | an assignment, `BUFFER-COPY` or `IMPORT` of a field with a `VALEXP`, which only `UPDATE`, `SET` and `PROMPT-FOR` run |
//! | PF001 | [`assign_when_order`]       | `strict.pitfalls`     | a `WHEN` of an `ASSIGN` that reads a value which an earlier pair of the same `ASSIGN` sets |
//! | PF002 | [`json_write_output`] | `strict.pitfalls` | `Write(OUTPUT lc)` of a `JsonObject`, `JsonArray` or `JsonConstruct`, which fails for a long document |
//! | PF003 | [`empty_then`] | `strict.pitfalls` | a `THEN` or `ELSE` with no statement, followed by `END`, which closes the enclosing block |
//! | PF004 | [`run_surplus_parenthesis`] | `strict.pitfalls` | a `RUN` whose argument list is followed by a surplus `)`, which the compiler reads as a compile-time argument |
//! | PF005 | [`app_error_without_number`] | `strict.pitfalls` | `NEW AppError("msg")` with one argument, which sets `ReturnValue` and no message |
//! | PF006 | [`buffer_compare_mode`] | `strict.pitfalls` | `BUFFER-COMPARE` with a string that is no mode in the place of the mode, such as the list of fields to leave out |
//! | PF007 | [`set_parameter_output`] | `strict.pitfalls` | `SET-PARAMETER` of a `CALL` object with mode `OUTPUT` or `INPUT-OUTPUT` and a value that is no variable |
//! | PF008 | [`find_next_not_caught`] | `strict.pitfalls` | `FIND NEXT` or `FIND PREV` with no `NO-ERROR` in a routine with a `CATCH`, which raises ENDKEY that no `CATCH` sees |
//! | PF009 | [`import_dynamic_extent`] | `strict.pitfalls` | `IMPORT` of a whole array declared with `EXTENT` and no number, which gives every element the first value |
//! | PF010 | [`time_format_decimal`] | `strict.pitfalls` | `STRING` of a `DECIMAL` with a time format such as `HH:MM:SS`, which raises error 148 |
//! | ST001 | [`abbreviated_schema_name`] | `style`               | a table or field name written as a proper prefix of its schema name (it has a fix) |
//! | ABLSEC017 | [`triggers_disabled`]   | `security`            | `DISABLE TRIGGERS` for a table that has a schema trigger which the statement switches off |
//! | ABLSEC018 | [`metaschema_write`]    | `security`            | a create, update or delete of a record of `_User` or another metaschema table |
//! | ABLSEC019 | [`table_write_policy`]  | `security`            | a write of a table from a file that `[workspace.lint.security.writers]` does not allow |
//! | ABLSEC020 | [`sensitive_field_logged`] | `security`        | a classified field written by `MESSAGE`, `PUT`, `EXPORT`, `DISPLAY` to a stream or file, or `LOG-MANAGER` |
//! | ABLSEC021 | [`sensitive_field_serialized`] | `security`    | `WRITE-JSON`, `WRITE-XML` or `SERIALIZE-ROW` of a record that holds a classified field |
//! | ABLSEC022 | [`credential_stored_plain`] | `security`       | a `credential` field stored from a known source with no digest or encryption |
//! | DP001 | [`deprecated_use`]          | `deprecation`         | a use of a declaration that its doc comment marks as deprecated |
//!
//! The `HD` rules read one analysis of the file's dynamic objects
//! (`oxabl_handles`), the `LK` rules and `TX001`-`TX005` one analysis of
//! its buffer scopes, transactions and locks (`oxabl_scope`), the `DB`
//! rules one analysis of its database effects (`oxabl_effects`) over the same
//! scopes, and the `NL` rules one analysis of its failed finds
//! (`oxabl_nulls`) over them too. `NL005` reads only the control-flow graphs (`oxabl_flow`). Each is made once per [`Registry::run_where`] through [`RunShared`]
//! and only when one of its rules is enabled.
//!
//! A finding that sits in an include file is dropped when the includer is
//! linted. A context-free rule reports it once, in the include file itself,
//! when a client lints that file as a root (`oxabl check <dir>` does so for
//! every `.i` file it walks; an editor does so for an open buffer). The fragment
//! is expanded with no includer, so a finding on a statement that an includer
//! can change (a `{...}` reference, an `&IF`) is lower confidence: see
//! [`fragment`].
//!

use oxabl_ast::StmtList;
use oxabl_common::Diagnostic;
use oxabl_semantic::{AnalysisContext, Semantic};

mod df;
pub mod fragment;
pub mod hints;
pub mod rcode;
mod registry;
mod rules;
mod shared;

pub use df::{
    DF001, DF002, DF003, DF004, DF005, DF006, DF007, DF008, DF009, DF010, DF011, DF012, DF013,
    DfInput, DfProblem, Named, SchemaObject, SchemaUses, drops_used_object, duplicate_dump_name,
    format_type_mismatch, initial_type_mismatch, invalid_index_definition, invalid_valexp,
    mandatory_unknown_initial, missing_trigger_procedure, name_shadows_abbreviation,
    redundant_index, reserved_schema_name, sql_width_below_format, table_without_unique_index,
};
pub use registry::{
    BUILTIN_GROUPS, BUILTIN_RULES, CallsFn, DfFn, EffectsFn, EffectsSemFn, FnRule, HandlesFn,
    NullsFn, Registry, RegistryError, Rule, RuleFn, RuleGroup, RuleMeta, RuleTarget, ScopesFn,
    SecuritySeverity, Stability, groups,
};
pub use rules::{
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
pub use rules::{
    DP001, HD006, PF001, PF002, PF003, PF004, PF005, PF006, PF007, PF008, PF009, PF010,
    app_error_without_number, assign_when_order, buffer_compare_mode, deprecated_use, empty_then,
    find_next_not_caught, import_dynamic_extent, json_write_output, memptr_not_resized,
    run_surplus_parenthesis, set_parameter_output, time_format_decimal,
};
pub use shared::{CalleeSummaries, DeprecatedUse, DeprecatedUses, RunShared};

/// Run every built-in rule that `ctx.lint_severities` enables over `program`
/// + `sem` and return the combined diagnostics, in registry order.
///
/// Each diagnostic is reported at its rule's resolved severity: the configured
/// one, else the rule's default. For LINT0004, which emits both an error and a
/// warning variant, that one severity applies to both. Callers who need a
/// subset or their own rules use [`Registry`] directly.
pub fn lint_file(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    Registry::builtin_shared().run(program, sem, ctx)
}
