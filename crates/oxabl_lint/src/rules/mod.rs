//! The built-in rules.
//!
//! Each rule lives in its own file with inline tests. [`crate::Registry`]
//! registers and runs them.

pub mod abbreviated_schema_name;
pub mod app_error_without_number;
pub mod assign_when_order;
pub mod assigned_but_never_read;
pub mod block_var_used_outside;
pub mod break_group_skipped;
pub mod buffer_compare_mode;
pub mod class_buffer_moved;
pub mod class_buffer_unpositioned;
pub mod class_contracts;
pub mod class_name;
pub mod computed_event_name;
pub mod condition_false;
pub mod create_misses_mandatory;
pub mod create_misses_unique_key;
pub mod credential_stored_plain;
pub mod database_ambiguous_table;
pub mod default_lock;
pub mod delete_not_in_finally;
pub mod deprecated_use;
pub mod descending_inherited;
pub mod dynamic_invoke;
pub mod empty_then;
pub(crate) mod expression_index;
pub mod extent_out_of_range;
pub mod field_after_failed_find;
pub mod find_in_loop;
pub mod find_next_not_caught;
pub mod find_not_unique;
pub mod first_with_by;
mod for_phrase;
pub mod for_without_each;
pub mod handle_not_deleted;
pub mod implicit_transaction;
pub mod import_dynamic_extent;
pub mod json_write_output;
pub mod lob_field_misuse;
pub mod lock_outlives_transaction;
pub mod lock_upgrade_in_loop;
pub mod locked_never_true;
pub mod member_call_mismatch;
pub mod memptr_not_freed;
pub mod memptr_not_resized;
pub mod metaschema_write;
pub mod missing_no_undo;
pub mod missing_return;
pub mod missing_widget_pool;
pub mod not_on_indexed_logical;
pub mod nullable_db_field;
pub mod output_overwritten;
pub mod persistent_procedure_leak;
pub(crate) mod pitfall_support;
pub mod preselect_never_ends;
pub mod procedure_wide_transaction;
pub mod run_surplus_parenthesis;
pub mod run_value;
pub mod scope_widened;
mod security_support;
pub mod sensitive_field_logged;
pub mod sensitive_field_serialized;
pub mod set_parameter_output;
pub mod shared_state;
pub mod signature_mismatch;
pub(crate) mod statement_index;
pub mod super_procedure;
pub mod table_write_policy;
pub mod time_format_decimal;
// Facts shared by the security rules about classified fields.
mod local_values;
mod sensitive_support;
pub mod transaction_spans_call;
pub mod transaction_spans_ui;
pub mod triggers_disabled;
pub mod type_mismatch_assignment;
pub mod undefined_symbol;
pub mod unfollowed_handle_call;
pub mod unknown_in_comparison;
pub mod unknown_member;
pub mod unknown_propagation;
pub mod unknown_table_or_field;
pub mod unknown_use_index;
pub mod unresolved_call;
pub mod unused_symbol_shared;
pub mod unused_variable;
pub mod valexp_bypassed;
pub mod walked_index_changed;
pub mod where_fails_early;
pub mod whole_index_scan;

mod spelling;
mod undefined_names;

// The `RUN` statements and call-graph entries the call rules read.
mod call_support;
// The class default buffers, for DB008 and DB009.
pub(crate) mod class_buffer;
// What each CFG node does to the records of the buffers.
pub(crate) mod record_state;
// Wording and anchoring for the handle rules.
mod handle_support;
// Shared queries over the scope analysis for the lock and transaction rules.
mod lock_class_buffer;
pub(crate) mod lock_support;
// The window of a created record, shared by the integrity rules.
mod integrity_support;
// Related locations for the unknown-value rules.
mod null_support;
// Walk and source helpers for the syntactic strict rules.
mod syntactic;
#[cfg(test)]
mod test_ast;

/// Diagnostic code for `undefined-symbol` (LINT0001).
pub const LINT0001: &str = "LINT0001";
/// Diagnostic code for `unused-variable` (LINT0002).
pub const LINT0002: &str = "LINT0002";
/// Diagnostic code for `unknown-table-or-field` (LINT0003).
pub const LINT0003: &str = "LINT0003";
/// Diagnostic code for `type-mismatch-assignment` (LINT0004).
pub const LINT0004: &str = "LINT0004";
/// Diagnostic code for `block-var-used-outside` (LINT0005).
pub const LINT0005: &str = "LINT0005";
/// Diagnostic code for `assigned-but-never-read` (LINT0006).
pub const LINT0006: &str = "LINT0006";
/// Diagnostic code for `extent-out-of-range` (LINT0007).
pub const LINT0007: &str = "LINT0007";
/// Diagnostic code for `lob-field-misuse` (LINT0008).
pub const LINT0008: &str = "LINT0008";
/// Diagnostic code for `class-name-mismatch` (LINT0009).
pub const LINT0009: &str = "LINT0009";
/// Diagnostic code for `class-name-short-of-path` (LINT0010).
pub const LINT0010: &str = "LINT0010";
/// Diagnostic code for `database-ambiguous-table` (LINT0011).
pub const LINT0011: &str = "LINT0011";

/// Diagnostic code for `run-value` (CL001).
pub const CL001: &str = "CL001";
/// Diagnostic code for `dynamic-invoke` (CL002).
pub const CL002: &str = "CL002";
/// Diagnostic code for `signature-mismatch` (CL003).
pub const CL003: &str = "CL003";
/// Diagnostic code for `unresolved-call` (CL004).
pub const CL004: &str = "CL004";
/// Diagnostic code for `shared-state` (CL005).
pub const CL005: &str = "CL005";
/// Diagnostic code for `member-call-mismatch` (CL006).
pub const CL006: &str = "CL006";
/// Diagnostic code for `unknown-member` (CL007).
pub const CL007: &str = "CL007";
/// Diagnostic code for `missing-interface-member` (CL008).
pub const CL008: &str = "CL008";
/// Diagnostic code for `missing-abstract-member` (CL009).
pub const CL009: &str = "CL009";
/// Diagnostic code for `missing-override` (CL010).
pub const CL010: &str = "CL010";
/// Diagnostic code for `override-without-base` (CL011).
pub const CL011: &str = "CL011";
/// Diagnostic code for `output-overwritten` (`strict.calls`).
pub const CL015: &str = "CL015";
/// Diagnostic code for `computed-event-name` (CL012).
pub const CL012: &str = "CL012";
/// Diagnostic code for `unfollowed-handle-call` (CL013).
pub const CL013: &str = "CL013";
/// Diagnostic code for `super-procedure` (CL014).
pub const CL014: &str = "CL014";
/// Diagnostic code for `implicit-transaction` (TX001).
pub const TX001: &str = "TX001";
/// Diagnostic code for `procedure-wide-transaction` (TX002).
pub const TX002: &str = "TX002";
/// Diagnostic code for `transaction-spans-ui` (TX003).
pub const TX003: &str = "TX003";
/// Diagnostic code for `transaction-spans-call` (TX004).
pub const TX004: &str = "TX004";
/// Diagnostic code for `scope-widened` (TX005).
pub const TX005: &str = "TX005";
/// Diagnostic code for `missing-no-undo` (TX006).
pub const TX006: &str = "TX006";

/// Diagnostic code for `handle-not-deleted` (HD001).
pub const HD001: &str = "HD001";
/// Diagnostic code for `delete-not-in-finally` (HD002).
pub const HD002: &str = "HD002";
/// Diagnostic code for `persistent-procedure-leak` (HD003).
pub const HD003: &str = "HD003";
/// Diagnostic code for `memptr-not-freed` (HD004).
pub const HD004: &str = "HD004";
/// Diagnostic code for `missing-widget-pool` (HD005).
pub const HD005: &str = "HD005";

/// Diagnostic code for `default-lock` (LK001).
pub const LK001: &str = "LK001";
/// Diagnostic code for `lock-outlives-transaction` (LK002).
pub const LK002: &str = "LK002";
/// Diagnostic code for `lock-upgrade-in-loop` (LK003).
pub const LK003: &str = "LK003";
/// Diagnostic code for `locked-never-true` (LK004).
pub const LK004: &str = "LK004";

/// Diagnostic code for `find-in-loop` (DB001).
pub const DB001: &str = "DB001";
/// Diagnostic code for `whole-index-scan` (DB002).
pub const DB002: &str = "DB002";
/// Diagnostic code for `find-not-unique` (DB005).
pub const DB005: &str = "DB005";
/// Diagnostic code for `unknown-use-index` (DB006).
pub const DB006: &str = "DB006";
/// Diagnostic code for `break-group-skipped` (DB007).
pub const DB007: &str = "DB007";
/// Diagnostic code for `class-buffer-moved` (DB008).
pub const DB008: &str = "DB008";
/// Diagnostic code for `class-buffer-unpositioned` (DB009).
pub const DB009: &str = "DB009";
/// Diagnostic code for `condition-always-false` (DB010).
pub const DB010: &str = "DB010";
/// Diagnostic code for `first-with-by` (DB011).
pub const DB011: &str = "DB011";
/// Diagnostic code for `walked-index-changed` (DB012).
pub const DB012: &str = "DB012";
/// Diagnostic code for `where-fails-early` (DB013).
pub const DB013: &str = "DB013";
/// Diagnostic code for `preselect-never-ends` (DB014).
pub const DB014: &str = "DB014";
/// Diagnostic code for `descending-inherited` (DB015).
pub const DB015: &str = "DB015";
/// Diagnostic code for `for-without-each` (DB016).
pub const DB016: &str = "DB016";
/// Diagnostic code for `not-on-indexed-logical` (DB017).
pub const DB017: &str = "DB017";

/// Diagnostic code for `field-after-failed-find` (NL003).
pub const NL003: &str = "NL003";

/// Diagnostic code for `nullable-db-field` (NL004).
pub const NL004: &str = "NL004";

/// Diagnostic code for `unknown-in-comparison` (NL001).
pub const NL001: &str = "NL001";

/// Diagnostic code for `unknown-propagation` (NL002).
pub const NL002: &str = "NL002";

/// Diagnostic code for `missing-return` (NL005).
pub const NL005: &str = "NL005";

/// Diagnostic code for `create-misses-mandatory` (IG001).
pub const IG001: &str = "IG001";
/// Diagnostic code for `create-misses-unique-key` (IG002).
pub const IG002: &str = "IG002";
/// Diagnostic code for `valexp-bypassed` (IG003).
pub const IG003: &str = "IG003";

/// Diagnostic code for `triggers-disabled` (ABLSEC017).
pub const ABLSEC017: &str = "ABLSEC017";

/// Diagnostic code for `metaschema-write` (ABLSEC018).
pub const ABLSEC018: &str = "ABLSEC018";

/// Diagnostic code for `table-write-policy` (ABLSEC019).
pub const ABLSEC019: &str = "ABLSEC019";

/// Diagnostic code for `sensitive-field-logged` (ABLSEC020).
pub const ABLSEC020: &str = "ABLSEC020";

/// Diagnostic code for `sensitive-field-serialized` (ABLSEC021).
pub const ABLSEC021: &str = "ABLSEC021";

/// Diagnostic code for `credential-stored-plain` (ABLSEC022).
pub const ABLSEC022: &str = "ABLSEC022";

/// Diagnostic code for `abbreviated-schema-name` (ST001).
pub const ST001: &str = "ST001";

/// Diagnostic code for `assign-when-order` (PF001).
pub const PF001: &str = "PF001";

/// Diagnostic code for `json-write-output` (PF002).
pub const PF002: &str = "PF002";

/// Diagnostic code for `empty-then` (PF003).
pub const PF003: &str = "PF003";

/// Diagnostic code for `run-surplus-parenthesis` (PF004).
pub const PF004: &str = "PF004";

/// Diagnostic code for `app-error-without-number` (PF005).
pub const PF005: &str = "PF005";

/// Diagnostic code for `buffer-compare-mode` (PF006).
pub const PF006: &str = "PF006";

/// Diagnostic code for `set-parameter-output` (PF007).
pub const PF007: &str = "PF007";

/// Diagnostic code for `find-next-not-caught` (PF008).
pub const PF008: &str = "PF008";

/// Diagnostic code for `import-dynamic-extent` (PF009).
pub const PF009: &str = "PF009";

/// Diagnostic code for `time-format-decimal` (PF010).
pub const PF010: &str = "PF010";

/// Diagnostic code for `memptr-not-resized` (HD006).
pub const HD006: &str = "HD006";

/// Diagnostic code for `deprecated-use` (DP001).
pub const DP001: &str = "DP001";
