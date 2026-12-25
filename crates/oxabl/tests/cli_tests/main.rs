//! Consolidated `cli_tests` integration tests for `oxabl`.
//!
//! Grouping independent integration test modules into one binary avoids linking
//! dozens of nearly identical executables on every test run.

#[path = "../common/mod.rs"]
mod common;
#[path = "../common/quick_fix_project.rs"]
mod project;
#[cfg(unix)]
#[path = "../lsp/session.rs"]
mod session;
// Only `class_members_cli` reads it, and that module is for Unix.
#[cfg(unix)]
#[path = "../class_members_ws/mod.rs"]
mod ws;

mod accepted_forms_cli;
mod analyze_collector;
mod baseline_cli;
mod block_definitions_cli;
mod builtin_calls_cli;
mod builtin_members_cli;
mod builtin_types_cli;
mod call_argument_modes_cli;
mod check_builtin_counts;
mod check_include_spelling;
mod check_lex_parse_counts;
mod check_producer_prefilter;
mod check_producer_scan;
#[cfg(debug_assertions)]
mod check_scope_search;
mod check_sem0001;
mod check_source_maps;
mod check_summary_cli;
mod ci_output_cli;
mod class_contracts_cli;
#[cfg(unix)]
mod class_members_cli;
mod class_name_cli;
mod clean_cli;
mod command_text_cli;
mod condition_cli;
mod config_choice_cli;
mod config_schema_cli;
mod conformance_cli;
#[cfg(unix)]
mod create_triggers;
mod database_ambiguous_table_cli;
mod debug_adapter_cli;
mod debug_method_cli;
mod debug_pasoe_cli;
mod debug_paths_cli;
mod debug_rules_cli;
mod debug_sessions_cli;
mod debug_variables_cli;
#[cfg(unix)]
mod deep_nesting;
mod deprecated_use_cli;
mod doc_cli;
mod doc_snapshot;
mod dotnet_catalog_cli;
mod effects_cli;
mod encrypted_source_cli;
mod event_forms_cli;
mod event_handler_cli;
mod exit_codes;
mod explain_calls_cli;
mod explain_cli;
mod explain_fields_cli;
mod explain_inherited_records_cli;
mod explain_like_cli;
mod explain_unknown_read_cli;
mod features_cli;
mod field_classes_cli;
mod fix_cli;
mod format_cli;
mod format_df_cli;
mod format_stability;
mod generic_header_cli;
mod handles_recovered_cli;
mod head_parse_forms_cli;
mod hints_cli;
mod include_arg_quotes_cli;
mod include_findings_cli;
mod include_includers_cli;
mod include_parse_error_cli;
mod include_path_config;
mod include_reference_end_cli;
mod include_strict_cli;
mod include_widget_pool_cli;
mod init_cli;
mod input_frame_cli;
mod integrity_cli;
mod keyword_class_cli;
#[cfg(unix)]
mod large_inputs;
mod lint0004_cli;
mod missing_return_cli;
mod multi_database_classes_cli;
mod multi_database_outputs;
mod no_schema_records_cli;
mod one_database_parity;
mod open_query_cli;
#[cfg(unix)]
mod organize_usings_cli;
mod panic_containment_cli;
mod parity_cli;
mod preprocessor_limits;
mod publish_from_cli;
mod qualified_buffer_cli;
mod qualified_record_cli;
mod quick_fix_cli;
#[cfg(unix)]
mod quick_fix_lock_cli;
#[cfg(unix)]
mod quick_fix_unused_cli;
#[cfg(unix)]
mod quick_fix_using_cli;
mod quick_fixes_json_cli;
mod quoted_class_name_cli;
mod rcode_cli;
mod read_counts;
mod related_cli;
// The scripts need a POSIX shell.
#[cfg(unix)]
mod release_vsix_script;
mod rename_blockers_cli;
mod rename_cli;
mod schema_cache;
mod schema_check_cli;
mod schema_check_multi_cli;
mod schema_delta_cli;
mod schema_diff_cli;
mod schema_layout_cli;
mod schema_named_twice_cli;
mod schema_rename_cli;
mod schema_rules_cli;
mod security_cli;
mod sensitive_cli;
mod skill_cli;
mod skill_drift;
mod skill_rules;
mod skill_toml;
mod source_encoding_cli;
mod strict_calls_probe_cli;
mod strict_fixtures_cli;
mod string_include_cli;
#[cfg(unix)]
mod strip_appbuilder_cli;
#[cfg(unix)]
mod substitution_includes;
mod trigger_buffers_cli;
mod undefined_macro_expansion;
mod unjudged_symbols_reporting;
mod unknown_member_cli;
mod unseen_qualifier_cli;
mod unused_cli;
mod unused_in_skipped_branch_cli;
mod user_text_cli;
mod var_modifiers_cli;
mod version_cli;
mod vscode_lm_tools;
mod vscode_snippets;
mod watch_cli;
