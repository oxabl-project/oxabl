//! Consolidated `lsp_tests` integration tests for `oxabl`.
//!
//! Grouping independent integration test modules into one binary avoids linking
//! dozens of nearly identical executables on every test run.
//!
//! The Windows job `windows-lsp` runs this binary too. A module with `#[cfg(unix)]` is not
//! ported to Windows.

#[path = "../common/mod.rs"]
mod common;
#[path = "../lsp/completion.rs"]
mod completion;
#[path = "../lsp/session.rs"]
mod session;
#[path = "../class_members_ws/mod.rs"]
mod ws;

mod bare_field_lsp;
mod block_class_variable_lsp;
mod builtin_members_lsp;
mod builtin_navigation_lsp;
mod builtin_references_lsp;
mod builtin_sources_lsp;
mod class_members_lsp;
mod class_name_lsp;
mod code_actions_lsp;
mod compile_view_lsp;
#[cfg(unix)]
mod completion_budget_lsp;
mod completion_call_fill_lsp;
mod completion_cases_lsp;
mod completion_handles_lsp;
mod completion_include_lsp;
mod completion_joins_lsp;
mod completion_keywords_lsp;
mod completion_members_extra_lsp;
mod completion_members_lsp;
mod completion_names_lsp;
mod completion_phrase_lsp;
#[cfg(unix)]
mod completion_prewarm_lsp;
mod completion_records_lsp;
mod completion_review_lsp;
mod completion_run_include_lsp;
mod completion_snippets_lsp;
#[cfg(unix)]
mod completion_types_lsp;
mod connection_queue_daemon;
mod daemon_cli_smoke;
mod daemon_exit_lsp;
mod daemon_start_lsp;
mod definition_lsp;
mod df_document_lsp;
mod df_format_lsp;
mod df_outline_waits_lsp;
mod df_references_lsp;
mod dlc_sources_lsp;
mod doc_comments_lsp;
mod doc_entry_lsp;
mod document_highlight_lsp;
mod document_link_lsp;
#[cfg(unix)]
mod edit_waits_lsp;
mod encrypted_source_lsp;
mod expanded_unit_lsp;
mod field_classes_lsp;
mod folding_selection_lsp;
mod hierarchy_index_lsp;
mod hierarchy_lsp;
mod hints_lsp;
mod hover_cancel_lsp;
mod hover_effects_lsp;
mod hover_effects_unknown_read_lsp;
mod hover_like_lsp;
mod hover_lsp;
mod inactive_regions_lsp;
mod include_nested_args_lsp;
mod include_parse_error_lsp;
mod includer_context_lsp;
mod incremental_pass_lsp;
mod incremental_pass_script_lsp;
mod index_store_lsp;
mod inlay_hints_lsp;
mod keyword_class_name_lsp;
#[cfg(unix)]
mod lex_parse_counts_lsp;
mod lsp_stdio_smoke;
mod mcp_stdio;
#[cfg(unix)]
mod multi_database_outputs_lsp;
mod navigation_sweep_lsp;
#[cfg(unix)]
mod one_database_parity_lsp;
mod open_burst_lsp;
mod open_query_lsp;
mod outline_includes_lsp;
mod outline_lsp;
mod quick_fix_lsp;
mod quoted_class_name_lsp;
mod range_formatting_lsp;
mod read_counts_lsp;
mod read_only_lsp;
mod refactor_lsp;
mod reference_lens_lsp;
mod references_lsp;
mod related_information_lsp;
mod rename_class_lsp;
mod rename_lsp;
mod rename_program_lsp;
mod schema_cache_lsp;
mod schema_layout_df_lsp;
mod schema_lsp;
mod schema_rename_lsp;
mod schema_usage_hover_lsp;
mod schema_usage_lsp;
mod security_lsp;
#[cfg(unix)]
mod semantic_tokens_lsp;
mod signature_help_builtin_lsp;
mod signature_help_include_lsp;
mod signature_help_lsp;
mod string_include_lsp;
mod style_preset_lsp;
mod token_cutoff_lsp;
mod tools_lsp;
mod transaction_blocks_lsp;
mod trigger_buffers_lsp;
mod watched_files_scope_lsp;
mod what_if_lsp;
mod workspace_symbol_lsp;
