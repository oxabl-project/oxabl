//! Consolidated `lsp_tests` integration tests for `oxabl`.
//!
//! Grouping independent integration test modules into one binary avoids linking
//! dozens of nearly identical executables on every test run.

#[path = "../common/mod.rs"]
mod common;
#[cfg(unix)]
#[path = "../lsp/completion.rs"]
mod completion;
#[cfg(unix)]
#[path = "../lsp/session.rs"]
mod session;
#[path = "../class_members_ws/mod.rs"]
mod ws;

#[cfg(unix)]
mod block_class_variable_lsp;
#[cfg(unix)]
mod builtin_members_lsp;
#[cfg(unix)]
mod builtin_navigation_lsp;
#[cfg(unix)]
mod builtin_references_lsp;
#[cfg(unix)]
mod builtin_sources_lsp;
#[cfg(unix)]
mod class_members_lsp;
#[cfg(unix)]
mod code_actions_lsp;
#[cfg(unix)]
mod compile_view_lsp;
#[cfg(unix)]
mod completion_budget_lsp;
#[cfg(unix)]
mod completion_call_fill_lsp;
#[cfg(unix)]
mod completion_cases_lsp;
#[cfg(unix)]
mod completion_handles_lsp;
#[cfg(unix)]
mod completion_include_lsp;
#[cfg(unix)]
mod completion_keywords_lsp;
#[cfg(unix)]
mod completion_members_extra_lsp;
#[cfg(unix)]
mod completion_members_lsp;
#[cfg(unix)]
mod completion_names_lsp;
#[cfg(unix)]
mod completion_phrase_lsp;
#[cfg(unix)]
mod completion_prewarm_lsp;
#[cfg(unix)]
mod completion_records_lsp;
#[cfg(unix)]
mod completion_review_lsp;
#[cfg(unix)]
mod completion_run_include_lsp;
#[cfg(unix)]
mod completion_snippets_lsp;
#[cfg(unix)]
mod completion_speed_lsp;
#[cfg(unix)]
mod completion_types_lsp;
#[cfg(unix)]
mod connection_queue_daemon;
#[cfg(unix)]
mod daemon_cli_smoke;
#[cfg(unix)]
mod daemon_exit_lsp;
#[cfg(unix)]
mod daemon_start_lsp;
#[cfg(unix)]
mod definition_lsp;
#[cfg(unix)]
mod doc_entry_lsp;
#[cfg(unix)]
mod document_highlight_lsp;
#[cfg(unix)]
mod document_link_lsp;
#[cfg(unix)]
mod edit_waits_lsp;
#[cfg(unix)]
mod encrypted_source_lsp;
#[cfg(unix)]
mod expanded_unit_lsp;
#[cfg(unix)]
mod folding_selection_lsp;
#[cfg(unix)]
mod hierarchy_index_lsp;
#[cfg(unix)]
mod hierarchy_lsp;
#[cfg(unix)]
mod hover_cancel_lsp;
#[cfg(unix)]
mod hover_effects_lsp;
#[cfg(unix)]
mod hover_effects_unknown_read_lsp;
#[cfg(unix)]
mod hover_like_lsp;
#[cfg(unix)]
mod hover_lsp;
#[cfg(unix)]
mod inactive_regions_lsp;
#[cfg(unix)]
mod include_nested_args_lsp;
#[cfg(unix)]
mod include_parse_error_lsp;
#[cfg(unix)]
mod includer_context_lsp;
#[cfg(unix)]
mod incremental_pass_lsp;
#[cfg(unix)]
mod incremental_pass_script_lsp;
#[cfg(unix)]
mod inlay_hints_lsp;
#[cfg(unix)]
mod lex_parse_counts_lsp;
#[cfg(unix)]
mod lsp_stdio_smoke;
#[cfg(unix)]
mod mcp_stdio;
#[cfg(unix)]
mod navigation_sweep_lsp;
#[cfg(unix)]
mod open_burst_lsp;
#[cfg(unix)]
mod outline_includes_lsp;
#[cfg(unix)]
mod outline_lsp;
#[cfg(unix)]
mod quick_fix_lsp;
#[cfg(unix)]
mod range_formatting_lsp;
#[cfg(unix)]
mod read_only_lsp;
#[cfg(unix)]
mod reference_lens_lsp;
#[cfg(unix)]
mod references_lsp;
#[cfg(unix)]
mod related_information_lsp;
#[cfg(unix)]
mod rename_lsp;
#[cfg(unix)]
mod schema_cache_lsp;
#[cfg(unix)]
mod schema_lsp;
#[cfg(unix)]
mod semantic_tokens_lsp;
#[cfg(unix)]
mod signature_help_builtin_lsp;
#[cfg(unix)]
mod signature_help_include_lsp;
#[cfg(unix)]
mod signature_help_lsp;
#[cfg(unix)]
mod tools_lsp;
#[cfg(unix)]
mod watched_files_scope_lsp;
#[cfg(unix)]
mod workspace_symbol_lsp;
