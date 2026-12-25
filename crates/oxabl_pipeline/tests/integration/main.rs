//! Consolidated integration tests for `oxabl_pipeline`.
//!
//! Grouping independent integration test modules into a single test binary
//! avoids linking dozens of nearly identical executables per test run.

mod class_name_span;
mod completion_database_cost;
mod completion_handle_cost;
mod completion_listing_cache;
mod completion_paths;
mod completion_types;
mod conditional_references;
mod databases;
mod dependency_section;
mod dotnet_features;
mod edge_gaps;
mod edge_history;
mod effect_summaries;
mod encrypted_source;
mod highlight_cost;
mod highlight_spans;
mod include_escaped_brace;
mod include_origin;
mod multi_database;
mod navigate_findings;
mod navigation_cost;
mod observations;
mod outline;
mod outline_includes;
mod predefined_names;
mod refactor_round_trip;
mod reference_search;
mod relations;
mod reverse;
mod root_relative_paths;
mod schema_document;
mod schema_hover_valexp;
mod schema_impact;
mod schema_layout_df;
mod schema_layout_view;
mod schema_lint;
mod schema_lint_multi;
mod schema_valexp;
mod shared_producers;
mod shared_run;
mod signature_include_root;
mod usage_index;
mod usage_judge;
mod usage_multi_database;
mod usage_scaling;
mod usage_uses;
