//! Consolidated integration tests for `oxabl_lint`.
//!
//! Grouping independent integration test modules into a single test binary
//! avoids linking dozens of nearly identical executables per test run.

mod support;

mod annotations;
mod cross_file_inheritance;
mod cross_file_inherited_data_members;
mod cross_file_inherited_records;
mod cross_file_run_and_shared;
mod cross_file_using;
mod database_ambiguous_table;
mod database_table_rules;
mod df_deltas;
mod df_engine;
mod df_indexes;
mod df_names;
mod df_scaling;
mod df_values;
mod field_effects;
mod format_option_expressions;
mod frame_fields;
mod handle_statements;
mod inherited_call_undefined_symbol;
mod integrity;
mod issue128_skipped_statement_reads;
mod issue79_block_recovery;
mod lint0001_builtin_audit;
mod lint0001_class_names;
mod lint0001_except_fields;
mod lint0001_residual_gaps;
mod lint0002_output_argument;
mod lint0002_table_parameter;
mod lint0003_except_fields;
mod lint0004_cross_file_reasons;
mod lint0004_extent_assignment;
mod lint0004_inheritance_assignability;
mod lint0004_lob_assignment;
mod lint0005_path_aware;
mod lint0006_dead_store;
mod lint0007_extent_out_of_range;
mod lint0008_lob_field_misuse;
mod lint_message_rendering;
mod metaschema;
mod method_call_chain_arguments;
mod multi_database;
mod overview_lists_every_rule;
mod record_field_resolution;
mod registry;
mod security;
mod sequences;
mod shared_walk;
mod skipped_tail_reads;
mod stream_io_file_name;
mod style;
mod var_statement_lists;
mod workfile_and_accum_phrase;
